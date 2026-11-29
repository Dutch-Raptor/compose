//! The loop primitive that every list rule goes through.

use std::ops::DerefMut;

use compose_error_codes::ErrorCode;
use ecow::eco_format;

use crate::kind::SyntaxKind;
use crate::parser::Parser;
use crate::set::{GROUP_KEEP, SyntaxSet, syntax_set};

/// Drives a list rule so that it always terminates and recovers in one place.
///
/// A rule loops with `while let Some(p) = &mut list.next(p) { … }`, parsing one element
/// per iteration through the scoped parser it is handed. Before each element, `next`:
///
/// - stops at the end of input or of the group around the list, or at a token in the
///   stop set;
/// - for a separated list, consumes separators and reports what is missing between them;
/// - when the previous element left the position unchanged, stops if a rule around the
///   list can use the token and otherwise consumes it, reporting it as unexpected unless
///   an error is already reported at this position.
///
/// Every element therefore starts at a later position or the list stops, whatever its
/// elements do. While an element is parsed, the recovery set holds the tokens of the rules
/// around the list, the stop set, the separator, and any anchors the list owns, so a
/// broken element stops at them instead of consuming them. See ADR 0033.
pub(crate) struct Repeat {
    /// Tokens at which the list stops before the end of input or of its group.
    stop: SyntaxSet,
    /// What an element is, for errors about missing or unexpected elements.
    expected_element_description: &'static str,
    /// The token between elements, if the list has one.
    separator: Option<Separator>,
    /// Tokens the list's own elements start with that rules inside an element must not
    /// consume, such as `let` for a statement list.
    ///
    /// The list owns them, so it never stops at one for a rule around it.
    anchors: SyntaxSet,
    /// Parser position at which the previous element began, or `None` before the first.
    previous: Option<usize>,
}

/// The separator of a list and how a missing one is reported.
#[derive(Clone, Copy)]
pub(crate) struct Separator {
    kind: SyntaxKind,
    /// Tokens that are taken for a mistyped separator when another element follows them
    /// on the same line.
    similar: SyntaxSet,
    /// Message for a separator missing between two elements.
    missing: &'static str,
    code: Option<&'static ErrorCode>,
}

impl Separator {
    /// A `,` separator, reported as `missing` when absent; `;` and `.` count as typos for it.
    pub(crate) const fn comma(missing: &'static str) -> Self {
        Self {
            kind: SyntaxKind::Comma,
            similar: syntax_set!(Semicolon, Dot),
            missing,
            code: None,
        }
    }

    /// Attaches `code` to the missing-separator error.
    pub(crate) const fn with_code(mut self, code: &'static ErrorCode) -> Self {
        self.code = Some(code);
        self
    }

    /// Returns the token kind of this separator.
    pub(crate) const fn kind(&self) -> SyntaxKind {
        self.kind
    }

    /// Reports this separator as missing just after the previous node, without consuming
    /// input.
    ///
    /// The error carries the `missing` message, a label suggesting the separator, and the
    /// code attached with [`with_code`](Self::with_code), if any.
    pub(crate) fn insert_missing(&self, p: &mut Parser) {
        let error = p
            .insert_error_before(self.missing)
            .with_label_message(eco_format!(
                "help: insert {} here",
                self.kind.descriptive_name()
            ));
        if let Some(code) = self.code {
            error.with_code(code);
        }
    }

    /// Reports the current token as this separator mistyped, and consumes it.
    fn replace_typo(&self, p: &mut Parser) {
        p.unexpected(self.missing, None)
            .with_label_message(eco_format!(
                "help: use {} here",
                self.kind.descriptive_name()
            ));
    }
}

impl Repeat {
    /// Creates a list without separators that runs to the end of input or of its group.
    pub(crate) fn new(expected_element_description: &'static str) -> Self {
        Self {
            stop: SyntaxSet::new(),
            expected_element_description,
            separator: None,
            anchors: SyntaxSet::new(),
            previous: None,
        }
    }

    /// Creates a list whose elements are separated by `separator`, which runs to the end
    /// of input or of its group.
    pub(crate) fn separated(expected: &'static str, separator: Separator) -> Self {
        Self {
            separator: Some(separator),
            ..Self::new(expected)
        }
    }

    /// Makes the list also stop at the tokens in `stop`, for a list that ends inside its
    /// group, such as the parameters of a lambda before its `->`.
    ///
    /// # Panics
    ///
    /// Panics if `stop` contains the list's separator, since the list could then never
    /// consume one.
    pub(crate) fn stopping_at(mut self, stop: SyntaxSet) -> Self {
        assert!(
            self.separator
                .is_none_or(|separator| !stop.contains(separator.kind)),
            "a list's separator does not end the list"
        );
        self.stop = stop;
        self
    }

    /// Declares tokens that start this list's elements and end a broken one.
    ///
    /// They join the recovery set while an element is parsed, and the list does not stop
    /// at them even when a rule around it can use them. A statement list names `let`
    /// here, for example.
    pub(crate) fn anchored(mut self, anchors: SyntaxSet) -> Self {
        self.anchors = anchors;
        self
    }

    /// Prepares the next element, or returns `None` when the list ends.
    ///
    /// The returned guard is the parser to parse the element with; it scopes the recovery
    /// set to the element.
    pub(crate) fn next<'p, 's>(
        &mut self,
        p: &'p mut Parser<'s>,
    ) -> Option<impl DerefMut<Target = Parser<'s>> + use<'p, 's>> {
        // Tokens a rule around the list can use; separators of an enclosing list are not
        // reachable from inside this one.
        let outer = p.recovery().intersect(GROUP_KEEP).without(self.anchors);
        if self.at_end(p) {
            return None;
        }
        self.close_previous(p, outer)?;
        self.skip_empty_slots(p);
        if self.at_end(p) {
            return None;
        }
        Some(self.begin(p, outer))
    }

    /// Reports whether the list ends at the current token.
    fn at_end(&self, p: &Parser) -> bool {
        p.end() || p.at_set(self.stop)
    }

    /// Reports whether the current token is this list's separator.
    fn at_separator(&self, p: &Parser) -> bool {
        self.separator.is_some_and(|separator| p.at(separator.kind))
    }

    /// Handles the token after the previous element, or at the start of the list.
    ///
    /// Consumes a separator, a mistyped separator, or a token the previous element made no
    /// progress on together with a separator after it. Returns `None` when a rule around the
    /// list can use the token, which ends the list.
    fn close_previous(&self, p: &mut Parser, outer: SyntaxSet) -> Option<()> {
        let Some(previous) = self.previous else {
            // A separator before the first element stands for a missing element.
            if self.at_separator(p) {
                p.expected(self.expected_element_description);
                p.eat();
            }
            return Some(());
        };
        if self.at_separator(p) {
            p.eat();
            return Some(());
        }
        if previous == p.token.start {
            // The previous element made no progress.
            if p.at_recovery_in(outer) {
                return None;
            }
            p.skip_unexpected(self.expected_element_description);
            // The skipped token takes the element's place, so a separator after it is the
            // one between elements.
            if self.at_separator(p) {
                p.eat();
            }
            return Some(());
        }
        let Some(separator) = self.separator else {
            return Some(());
        };
        if p.at_set(separator.similar) && p.followed_on_line_by_none_of(outer) {
            separator.replace_typo(p);
            return Some(());
        }
        if p.at_recovery_in(outer) {
            return None;
        }
        separator.insert_missing(p);
        Some(())
    }

    /// Consumes the separators at the current token, reporting each as a missing element.
    ///
    /// Runs after [`close_previous`](Self::close_previous), which has already consumed the
    /// separator or mistyped separator that may stand between two elements.
    fn skip_empty_slots(&self, p: &mut Parser) {
        while self.at_separator(p) {
            p.expected(self.expected_element_description);
            p.eat();
        }
    }

    /// Records the start of the next element and scopes the recovery set to it.
    fn begin<'p, 's>(
        &mut self,
        p: &'p mut Parser<'s>,
        outer: SyntaxSet,
    ) -> impl DerefMut<Target = Parser<'s>> + use<'p, 's> {
        let start = p.token.start;
        assert!(
            self.previous.is_none_or(|previous| previous < start),
            "every list element starts after the previous one"
        );
        self.previous = Some(start);
        let mut element = outer.union(self.stop).union(self.anchors);
        if let Some(separator) = self.separator {
            element = element.add(separator.kind);
        }
        p.recovering(element)
    }
}

#[cfg(test)]
mod tests {
    use std::ops::Range;

    use super::{Repeat, Separator};
    use crate::set::syntax_set;
    use crate::test_utils::test_parse;

    const MISSING_COMMA: &str = "expected a comma between array elements";

    /// Parses `code` as a body and returns each error's message, label, and source range.
    fn errors(code: &str) -> Vec<(String, Option<String>, Range<usize>)> {
        test_parse(code)
            .errors()
            .into_iter()
            .map(|error| {
                let range = error.span.range().expect("a list error has a source span");
                let label = error.label_message.map(|label| label.to_string());
                (error.message.to_string(), label, range)
            })
            .collect()
    }

    fn messages(code: &str) -> Vec<String> {
        errors(code)
            .into_iter()
            .map(|(message, ..)| message)
            .collect()
    }

    fn error(
        message: &str,
        label: Option<&str>,
        range: Range<usize>,
    ) -> (String, Option<String>, Range<usize>) {
        (message.to_owned(), label.map(str::to_owned), range)
    }

    #[test]
    #[should_panic(expected = "a list's separator does not end the list")]
    fn a_separator_in_the_stop_set_is_rejected() {
        let _ = Repeat::separated("an element", Separator::comma("expected a comma"))
            .stopping_at(syntax_set!(Comma, Gt));
    }

    #[test]
    fn separated_elements_report_nothing() {
        assert_eq!(errors("[a, b]"), []);
        assert_eq!(errors("[a,]"), []);
    }

    #[test]
    fn a_separator_before_the_first_element_reports_a_missing_element() {
        assert_eq!(
            errors("[, a]"),
            [error("expected an array element, got Comma", None, 1..2)]
        );
    }

    #[test]
    fn a_second_separator_reports_a_missing_element() {
        assert_eq!(
            errors("[a,, b]"),
            [error("expected an array element, got Comma", None, 3..4)]
        );
    }

    #[test]
    fn adjacent_elements_report_the_missing_separator() {
        assert_eq!(
            errors("[a b]"),
            [error(MISSING_COMMA, Some("help: insert `,` here"), 2..2)]
        );
    }

    #[test]
    fn a_similar_token_before_an_element_on_its_line_is_a_mistyped_separator() {
        assert_eq!(
            errors("[a; b]"),
            [error(MISSING_COMMA, Some("help: use `,` here"), 2..3)]
        );
    }

    #[test]
    fn a_similar_token_at_the_end_of_a_line_is_not_a_mistyped_separator() {
        assert!(
            !messages("[a;\n b]")
                .iter()
                .any(|message| message == MISSING_COMMA)
        );
    }

    #[test]
    fn a_token_no_element_starts_with_is_skipped_and_reported() {
        assert_eq!(
            errors("[a, ?]"),
            [error("expected an array element, got Question", None, 4..5)]
        );
    }

    #[test]
    fn a_skipped_token_at_a_reported_position_adds_no_error() {
        assert_eq!(
            errors("[a ? b]"),
            [error(MISSING_COMMA, Some("help: insert `,` here"), 2..2)]
        );
    }

    #[test]
    fn a_separator_after_a_skipped_token_separates_it_from_the_next_element() {
        assert_eq!(
            errors("[a ?, b]"),
            [error(MISSING_COMMA, Some("help: insert `,` here"), 2..2)]
        );
        assert_eq!(
            errors("[a, ?, b]"),
            [error("expected an array element, got Question", None, 4..5)]
        );
        // Only the first separator after the skipped token stands between elements.
        assert_eq!(
            errors("[a, ?,, b]"),
            [
                error("expected an array element, got Question", None, 4..5),
                error("expected an array element, got Comma", None, 6..7),
            ]
        );
    }

    #[test]
    fn the_list_leaves_a_token_a_rule_around_it_uses() {
        // After an element, no separator is reported before the outer token.
        assert_eq!(messages("{ [a }"), ["unclosed delimiter"]);
        // An element that makes no progress at the outer token ends the list unreported.
        assert_eq!(messages("{ [ }"), ["unclosed delimiter"]);
    }

    #[test]
    fn a_list_without_separators_skips_a_token_its_element_reported() {
        assert_eq!(
            errors("{ ? a }"),
            [error(
                "expected the start of an expression",
                Some("expected an expression here"),
                2..3
            )]
        );
    }
}
