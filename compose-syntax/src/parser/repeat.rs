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
/// - stops at the end of input or a token in the stop set;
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
    /// Tokens at which the list stops; the end of input always stops it.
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
    /// Parser position at which the previous element began.
    previous: Option<usize>,
    /// Whether an element began since the last separator.
    waiting_for_separator: bool,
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
    /// Creates a list without separators that stops at `stop`.
    pub(crate) fn new(stop: SyntaxSet, expected_element_description: &'static str) -> Self {
        Self {
            stop,
            expected_element_description,
            separator: None,
            anchors: SyntaxSet::new(),
            previous: None,
            waiting_for_separator: false,
        }
    }

    /// Creates a list whose elements are separated by `separator`.
    pub(crate) fn separated(stop: SyntaxSet, expected: &'static str, separator: Separator) -> Self {
        Self {
            separator: Some(separator),
            ..Self::new(stop, expected)
        }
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
        loop {
            if self.at_end(p) {
                return None;
            }

            let position = p.token.start;
            if let Some(separator) = self.separator
                && p.at(separator.kind)
            {
                if !self.waiting_for_separator {
                    p.expected(self.expected_element_description);
                }
                p.eat();
                self.waiting_for_separator = false;
                continue;
            }

            if self.previous == Some(position) {
                if p.at_recovery_in(outer) {
                    return None;
                }
                p.skip_unexpected(self.expected_element_description);
                // The skipped token already stands between the elements.
                self.waiting_for_separator = false;
                continue;
            }

            if let Some(separator) = self.separator
                && self.waiting_for_separator
            {
                if p.at_set(separator.similar) && p.followed_on_line_by_none_of(outer) {
                    separator.replace_typo(p);
                    self.waiting_for_separator = false;
                    continue;
                }
                if p.at_recovery_in(outer) {
                    return None;
                }
                separator.insert_missing(p);
            }

            self.previous = Some(position);
            self.waiting_for_separator = true;
            let mut element = outer.union(self.stop).union(self.anchors);
            if let Some(separator) = self.separator {
                element = element.add(separator.kind);
            }
            return Some(p.recovering(element));
        }
    }

    fn at_end(&mut self, p: &mut Parser<'_>) -> bool {
        p.end() || p.at_set(self.stop)
    }
}
