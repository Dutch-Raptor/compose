//! The delimiter groups of an input, matched before it is parsed.
//!
//! A group is an opener, `(`, `[`, or `{`, and the tokens up to where the group ends.
//! [`Groups`] assigns every opener its end before parsing starts, so the parser can
//! bound each group whatever its contents turn out to be (ADR 0038). `<` and `>` open
//! no group, because `<` is also a comparison.
//!
//! Openers and closers are matched by nesting first:
//!
//! - A closer that matches the innermost open group closes it.
//! - A closer that does not is the innermost group's mistyped closer when the next
//!   closer at its level on its line matches the group around it and not the innermost
//!   one, as the `)` in `f({ a ), b)`.
//! - Otherwise a closer that matches a group further out closes that group, and the
//!   groups inside it are unclosed. A closer that matches no open group ends none.
//! - Groups still open at the end of the input are unclosed.
//!
//! When nesting leaves no group unclosed, that is the whole answer, so balanced
//! delimiters never depend on indentation. Around an unclosed group the layout repairs
//! the answer, in this order:
//!
//! - **Late closers.** An unclosed group takes the closer of a group of its own kind
//!   directly inside it when the layout says that closer came too late for the inner
//!   group: the closer starts a line indented less than the inner opener's line, or a
//!   line at the inner group's level is indented no deeper than the inner opener's
//!   line. Either line must also be indented no deeper than the outer opener's line.
//!   The inner group is then the unclosed one.
//! - **Early ends.** An unclosed group ends before the first line at its own level that
//!   is indented no deeper than its opener's line, and an unclosed `(` or `[` also
//!   before a `;` at its level, since no statement ends inside one. Without either it
//!   ends where nesting ended it: before the closer of a group around it, or at the end
//!   of the input.
//! - **Stray closers.** A closer that ends no group is the mistyped closer of an unclosed
//!   group when it is the last token inside the group, or when it starts the line the
//!   group ends before and is indented like the group's opener line.
//!
//! Every group ends inside the group around it, however it was repaired.
//!
//! Indentation is the number of whitespace characters that start a line, so a tab
//! counts as one. A group whose contents start on a new line indented no deeper than
//! its opener's line has no layout to read, so late closers and early ends leave it
//! alone.

use crate::Lexer;
use crate::kind::SyntaxKind;
use crate::lexer::is_newline;

/// Where each group of an input ends.
#[derive(Debug)]
pub(crate) struct Groups {
    /// The opener offset and end of every group, in source order.
    ends: Vec<(usize, GroupEnd)>,
}

/// Where one group ends and what stands there.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct GroupEnd {
    /// Byte offset of the token at which the group ends.
    ///
    /// That token is the group's closer unless [`closer`](Self::closer) is
    /// [`Closer::Missing`], in which case it is the first token after the group, or
    /// the end of input.
    pub(crate) at: usize,
    pub(crate) closer: Closer,
}

/// What ends a group.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Closer {
    /// The closer that matches the opener.
    Matching,
    /// A closer of another kind, written where the matching one belongs.
    Mistyped,
    /// No closer: the group ends before the token at its end.
    Missing,
}

/// Returns the closer that ends a group opened by `kind`, or `None` when `kind` opens
/// no group.
pub(crate) const fn closer_of(kind: SyntaxKind) -> Option<SyntaxKind> {
    match kind {
        SyntaxKind::LeftParen => Some(SyntaxKind::RightParen),
        SyntaxKind::LeftBracket => Some(SyntaxKind::RightBracket),
        SyntaxKind::LeftBrace => Some(SyntaxKind::RightBrace),
        _ => None,
    }
}

/// Reports whether `kind` opens a group.
const fn is_opener(kind: SyntaxKind) -> bool {
    closer_of(kind).is_some()
}

/// Reports whether `kind` closes a group.
const fn is_closer(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::RightParen | SyntaxKind::RightBracket | SyntaxKind::RightBrace
    )
}

/// Reports whether `closer` is the closer that matches `opener`.
fn closes(opener: SyntaxKind, closer: SyntaxKind) -> bool {
    closer_of(opener) == Some(closer)
}

impl Groups {
    /// Matches the delimiters of the tokens that `lexer` produces from its position on.
    ///
    /// `text` is the input `lexer` reads.
    pub(crate) fn new(text: &str, lexer: Lexer) -> Self {
        let tokens = Token::all(text, lexer);
        let mut table = Table::match_nesting(&tokens);
        table.take_late_closers();
        table.end_unclosed_groups_early();
        table.take_stray_closers();
        debug_assert!(table.nests(), "every group ends inside the group around it");
        let ends = table
            .ends
            .iter()
            .enumerate()
            .filter_map(|(opener, end)| {
                let end = (*end)?;
                let end = GroupEnd {
                    at: tokens[end.at].start,
                    closer: end.closer,
                };
                Some((tokens[opener].start, end))
            })
            .collect();
        Self { ends }
    }

    /// Returns where the group whose opener starts at byte offset `opener` ends.
    ///
    /// # Panics
    ///
    /// Panics if no opener of the input starts at `opener`.
    pub(crate) fn end_of(&self, opener: usize) -> GroupEnd {
        let index = self
            .ends
            .binary_search_by_key(&opener, |(start, _)| *start)
            .expect("every opener the parser reaches has a group");
        self.ends[index].1
    }
}

/// One significant token of the input, as the parser sees it.
#[derive(Debug)]
struct Token {
    kind: SyntaxKind,
    /// Byte offset of the token's first character.
    start: usize,
    /// Whether a line break separates the token from the one before it.
    line_start: bool,
    /// Indentation of the line the token is on.
    indent: usize,
}

impl Token {
    /// Lexes every token the parser sees in `text`, ending with the end of input.
    ///
    /// Trivia and lexer errors are skipped, as the parser skips them.
    fn all(text: &str, mut lexer: Lexer) -> Vec<Self> {
        let mut tokens = Vec::new();
        let mut line_start = false;
        let mut indent = 0;
        loop {
            let start = lexer.cursor();
            let (kind, _) = lexer.next();
            if kind.is_trivia() || kind == SyntaxKind::Error {
                line_start |= lexer.newline();
                continue;
            }
            if line_start || tokens.is_empty() {
                indent = indent_of_line(text, start);
            }
            tokens.push(Token {
                kind,
                start,
                line_start,
                indent,
            });
            line_start = false;
            if kind == SyntaxKind::End {
                return tokens;
            }
        }
    }
}

/// Returns the indentation of the line that contains byte offset `at` of `text`.
///
/// Measuring walks back only to the start of that line.
fn indent_of_line(text: &str, at: usize) -> usize {
    let line = text[..at]
        .char_indices()
        .rev()
        .find(|(_, character)| is_newline(*character))
        .map_or(0, |(index, character)| index + character.len_utf8());
    text[line..]
        .chars()
        .take_while(|character| matches!(character, ' ' | '\t'))
        .count()
}

/// The groups of a token sequence while their ends are decided, by token index.
struct Table<'t> {
    /// The tokens, ending with the end of input.
    tokens: &'t [Token],
    /// The end of the group each token opens, or `None` for a token that opens none.
    ends: Vec<Option<End>>,
}

/// Where a group ends, by token index.
#[derive(Clone, Copy)]
struct End {
    /// Index of the token at which the group ends: its closer, or the first token after
    /// the group when the closer is missing.
    at: usize,
    closer: Closer,
}

impl<'t> Table<'t> {
    /// Matches the openers and closers of `tokens` by nesting.
    fn match_nesting(tokens: &'t [Token]) -> Self {
        let mut table = Self {
            tokens,
            ends: vec![None; tokens.len()],
        };
        let mut open: Vec<usize> = Vec::new();
        for (index, token) in tokens.iter().enumerate() {
            if is_opener(token.kind) {
                open.push(index);
                continue;
            }
            if !is_closer(token.kind) {
                continue;
            }
            if table.is_meant_for_innermost(&open, index) {
                let innermost = open.pop().expect("a closer is meant for an open group");
                table.end(innermost, index, Closer::Mistyped);
                continue;
            }
            let Some(depth) = open
                .iter()
                .rposition(|&opener| closes(tokens[opener].kind, token.kind))
            else {
                // A closer that matches no open group ends none.
                continue;
            };
            for opener in open.drain(depth + 1..) {
                table.end(opener, index, Closer::Missing);
            }
            let opener = open.pop().expect("the matched opener is open");
            table.end(opener, index, Closer::Matching);
        }
        let end_of_input = tokens.len() - 1;
        for opener in open {
            table.end(opener, end_of_input, Closer::Missing);
        }
        table
    }

    /// Reports whether the closer at `closer` is the mistyped closer of the innermost of
    /// the `open` groups: it does not match that group, and the next closer at its level
    /// on its line matches the group around it but not the innermost one.
    fn is_meant_for_innermost(&self, open: &[usize], closer: usize) -> bool {
        let [.., around, innermost] = *open else {
            return false;
        };
        let kind = |index: usize| self.tokens[index].kind;
        !closes(kind(innermost), kind(closer))
            && self
                .next_closer_on_line(closer)
                .is_some_and(|next| closes(kind(around), next) && !closes(kind(innermost), next))
    }

    /// Returns the kind of the first closer after the token at `index` that is on the same
    /// line and closes no opener after `index`.
    fn next_closer_on_line(&self, index: usize) -> Option<SyntaxKind> {
        let mut depth = 0usize;
        for token in self.tokens[index + 1..]
            .iter()
            .take_while(|token| !token.line_start)
        {
            if is_opener(token.kind) {
                depth += 1;
            } else if is_closer(token.kind) {
                match depth.checked_sub(1) {
                    Some(outer) => depth = outer,
                    None => return Some(token.kind),
                }
            }
        }
        None
    }

    /// Gives each unclosed group the closer of a group of its own kind directly inside it
    /// whose closer, by the layout, came too late for that inner group.
    ///
    /// Outer groups are repaired first, so an inner group that becomes unclosed is repaired
    /// in turn.
    fn take_late_closers(&mut self) {
        for outer in 0..self.tokens.len() {
            let Some(end) = self.unclosed_end(outer) else {
                continue;
            };
            let late = self.level(outer, end).find_map(|inner| {
                let End {
                    at: closer,
                    closer: Closer::Matching,
                } = self.ends[inner]?
                else {
                    return None;
                };
                let same_kind = self.tokens[inner].kind == self.tokens[outer].kind;
                (same_kind && self.closes_late(inner, closer, self.tokens[outer].indent))
                    .then_some((inner, closer))
            });
            if let Some((inner, closer)) = late {
                self.end(outer, closer, Closer::Matching);
                self.end(inner, closer, Closer::Missing);
            }
        }
    }

    /// Reports whether the layout says the group opened at `opener` ended before its
    /// `closer`, at a line indented no deeper than `outer_indent`.
    fn closes_late(&self, opener: usize, closer: usize, outer_indent: usize) -> bool {
        if !self.has_layout(opener, closer) {
            return false;
        }
        let indent = self.tokens[opener].indent;
        let dedent = |index: usize| {
            let token = &self.tokens[index];
            token.line_start && token.indent <= outer_indent
        };
        (dedent(closer) && self.tokens[closer].indent < indent)
            || self
                .level(opener, closer)
                .any(|index| dedent(index) && self.tokens[index].indent <= indent)
    }

    /// Ends every unclosed group before the first line at its own level that is indented
    /// no deeper than its opener's line, and an unclosed `(` or `[` also before a `;` at
    /// its level.
    ///
    /// Inner groups are placed first, so the tokens an inner group gives up count at the
    /// level of the group around it.
    fn end_unclosed_groups_early(&mut self) {
        for opener in (0..self.tokens.len()).rev() {
            let Some(end) = self.unclosed_end(opener) else {
                continue;
            };
            let indent = self.tokens[opener].indent;
            let has_layout = self.has_layout(opener, end);
            // No statement ends directly inside parentheses or brackets.
            let ends_at_semicolon = self.tokens[opener].kind != SyntaxKind::LeftBrace;
            let early = self.level(opener, end).find(|&index| {
                let token = &self.tokens[index];
                (has_layout && token.line_start && token.indent <= indent)
                    || (ends_at_semicolon && token.kind == SyntaxKind::Semicolon)
            });
            if let Some(at) = early {
                self.end(opener, at, Closer::Missing);
            }
        }
    }

    /// Gives each unclosed group a closer that ends no group as its mistyped closer, when
    /// the closer is the group's last token, or starts the line the group ends before and
    /// is indented like the opener's line.
    ///
    /// A last token that several groups share goes to the innermost of them, and a line
    /// that several groups end before goes to the outermost, so every group still ends
    /// inside the group around it.
    fn take_stray_closers(&mut self) {
        let tokens = self.tokens;
        let mut claimed = vec![false; tokens.len()];
        for end in self.ends.iter().flatten() {
            claimed[end.at] |= end.closer != Closer::Missing;
        }
        let is_stray =
            |claimed: &[bool], index: usize| is_closer(tokens[index].kind) && !claimed[index];
        for opener in (0..tokens.len()).rev() {
            let Some(end) = self.unclosed_end(opener) else {
                continue;
            };
            let last = end - 1;
            if last > opener && is_stray(&claimed, last) {
                self.end(opener, last, Closer::Mistyped);
                claimed[last] = true;
            }
        }
        for opener in 0..tokens.len() {
            let Some(end) = self.unclosed_end(opener) else {
                continue;
            };
            let after = &tokens[end];
            if is_stray(&claimed, end) && after.line_start && after.indent == tokens[opener].indent
            {
                self.end(opener, end, Closer::Mistyped);
                claimed[end] = true;
            }
        }
    }

    /// Reports whether every group ends inside the group around it.
    fn nests(&self) -> bool {
        // The index after the last token of each group the scan is inside, innermost last.
        let mut around: Vec<usize> = Vec::new();
        for (opener, end) in self.ends.iter().enumerate() {
            while around.last().is_some_and(|&outer| outer <= opener) {
                around.pop();
            }
            if end.is_none() {
                continue;
            }
            let after = self.after(opener);
            if around.last().is_some_and(|&outer| after > outer) {
                return false;
            }
            around.push(after);
        }
        true
    }

    /// Records that the group opened at `opener` ends at `at` with `closer`.
    fn end(&mut self, opener: usize, at: usize, closer: Closer) {
        self.ends[opener] = Some(End { at, closer });
    }

    /// Returns where the group opened at `opener` ends when its closer is missing, or
    /// `None` when it has one or `opener` opens no group.
    fn unclosed_end(&self, opener: usize) -> Option<usize> {
        match self.ends[opener]? {
            End {
                at,
                closer: Closer::Missing,
            } => Some(at),
            _ => None,
        }
    }

    /// Returns the tokens at the level of the group opened at `opener` that come before
    /// `end`: the tokens inside it that no group inside it holds, and the openers of those
    /// groups.
    fn level(&self, opener: usize, end: usize) -> impl Iterator<Item = usize> + '_ {
        std::iter::successors(Some(opener + 1), |&index| Some(self.after(index)))
            .take_while(move |&index| index < end)
    }

    /// Returns the index of the token after the one at `index`, or after its whole group
    /// when it is an opener.
    fn after(&self, index: usize) -> usize {
        match self.ends[index] {
            None => index + 1,
            Some(End {
                at,
                closer: Closer::Missing,
            }) => at,
            Some(End { at, .. }) => at + 1,
        }
    }

    /// Reports whether the layout of the group opened at `opener` and ending at `end` can
    /// say where it ends: its contents start on the opener's line, or on a later line
    /// indented deeper than the opener's.
    fn has_layout(&self, opener: usize, end: usize) -> bool {
        let first = opener + 1;
        let token = &self.tokens[first];
        first == end || !token.line_start || token.indent > self.tokens[opener].indent
    }
}

#[cfg(test)]
mod tests {
    use super::{Closer, Groups};
    use crate::Lexer;
    use crate::test_utils::test_file_id;

    /// Returns, for every opener in `text`, the text from it to its end and what ends it.
    ///
    /// The text of a group without a closer leaves out the trivia before its end.
    fn groups(text: &str) -> Vec<(&str, Closer)> {
        let table = Groups::new(text, Lexer::new(text, test_file_id()));
        table
            .ends
            .iter()
            .map(|(opener, end)| {
                let through = match end.closer {
                    Closer::Missing => end.at,
                    _ => end.at + 1,
                };
                (text[*opener..through].trim_end(), end.closer)
            })
            .collect()
    }

    #[test]
    fn balanced_delimiters_match_by_nesting() {
        assert_eq!(
            groups("f(a, [b], { c })"),
            [
                ("(a, [b], { c })", Closer::Matching),
                ("[b]", Closer::Matching),
                ("{ c }", Closer::Matching),
            ]
        );
    }

    #[test]
    fn angle_brackets_open_no_group() {
        assert_eq!(groups("a < b"), []);
        assert_eq!(groups("f<(T)>"), [("(T)", Closer::Matching)]);
    }

    #[test]
    fn delimiters_in_strings_and_comments_open_no_group() {
        assert_eq!(groups("\"(\" // {\n[]"), [("[]", Closer::Matching)]);
    }

    #[test]
    fn a_closer_of_an_outer_group_ends_the_groups_inside_it_unclosed() {
        assert_eq!(
            groups("(a { b [ c ) d"),
            [
                ("(a { b [ c )", Closer::Matching),
                ("{ b [ c", Closer::Missing),
                ("[ c", Closer::Missing),
            ]
        );
    }

    #[test]
    fn a_closer_that_matches_no_open_group_ends_none() {
        assert_eq!(groups("{ a ) b }"), [("{ a ) b }", Closer::Matching)]);
        assert_eq!(groups(") a"), []);
    }

    #[test]
    fn a_closer_followed_on_its_line_by_the_closer_of_the_group_around_is_mistyped() {
        assert_eq!(
            groups("foo({ let a = 1 + ), 2);"),
            [
                ("({ let a = 1 + ), 2)", Closer::Matching),
                ("{ let a = 1 + )", Closer::Mistyped),
            ]
        );
        assert_eq!(
            groups("[a, (b ], c]"),
            [
                ("[a, (b ], c]", Closer::Matching),
                ("(b ]", Closer::Mistyped)
            ]
        );
        // Groups opened after the closer do not count.
        assert_eq!(
            groups("[ { a ) f(b) ]"),
            [
                ("[ { a ) f(b) ]", Closer::Matching),
                ("{ a )", Closer::Mistyped),
                ("(b)", Closer::Matching),
            ]
        );
    }

    #[test]
    fn a_closer_followed_on_its_line_by_the_innermost_closer_stays_stray() {
        assert_eq!(
            groups("[ { a ) }]"),
            [
                ("[ { a ) }]", Closer::Matching),
                ("{ a ) }", Closer::Matching)
            ]
        );
        // On another line, the next closer says nothing.
        assert_eq!(
            groups(
                "( { a )
)"
            ),
            [("( { a )", Closer::Matching), ("{ a", Closer::Missing)]
        );
    }

    #[test]
    fn groups_still_open_at_the_end_of_input_end_there() {
        assert_eq!(
            groups("{ a ( b"),
            [("{ a ( b", Closer::Missing), ("( b", Closer::Missing)]
        );
    }

    #[test]
    fn balanced_delimiters_ignore_indentation() {
        assert_eq!(
            groups("{\n    a\nb\n        }"),
            [("{\n    a\nb\n        }", Closer::Matching)]
        );
    }

    #[test]
    fn an_unclosed_group_ends_before_a_line_indented_no_deeper_than_its_opener() {
        assert_eq!(
            groups("fn f() {\n    a\n\nfn g() {}"),
            [
                ("()", Closer::Matching),
                ("{\n    a", Closer::Missing),
                ("()", Closer::Matching),
                ("{}", Closer::Matching),
            ]
        );
        assert_eq!(groups("    { a\n    b"), [("{ a", Closer::Missing)]);
    }

    #[test]
    fn a_dedent_inside_a_nested_group_does_not_end_the_group_around_it() {
        assert_eq!(
            groups("{ a(\nb\n)\n    c"),
            [
                ("{ a(\nb\n)\n    c", Closer::Missing),
                ("(\nb\n)", Closer::Matching),
            ]
        );
    }

    #[test]
    fn an_unclosed_group_without_a_dedent_ends_where_nesting_ended_it() {
        assert_eq!(
            groups("(\n    { a\n        b )"),
            [
                ("(\n    { a\n        b )", Closer::Matching),
                ("{ a\n        b", Closer::Missing),
            ]
        );
    }

    #[test]
    fn an_unclosed_parenthesis_or_bracket_ends_before_a_semicolon_at_its_level() {
        assert_eq!(
            groups("f(a, { b; };\nc"),
            [
                ("(a, { b; }", Closer::Missing),
                ("{ b; }", Closer::Matching)
            ]
        );
        assert_eq!(groups("[a;"), [("[a", Closer::Missing)]);
        assert_eq!(groups("{ a; b"), [("{ a; b", Closer::Missing)]);
    }

    #[test]
    fn an_unclosed_group_takes_a_closer_indented_less_than_the_inner_opener() {
        assert_eq!(
            groups("{\n    if x {\n        a\n}\nb"),
            [
                ("{\n    if x {\n        a\n}", Closer::Matching),
                ("{\n        a", Closer::Missing),
            ]
        );
    }

    #[test]
    fn an_unclosed_group_takes_the_closer_of_an_inner_group_with_a_dedent_inside() {
        assert_eq!(
            groups("{ use a::{b,\nlet c = 4; }"),
            [
                ("{ use a::{b,\nlet c = 4; }", Closer::Matching),
                ("{b,", Closer::Missing),
            ]
        );
    }

    #[test]
    fn an_oddly_indented_inner_group_keeps_its_closer() {
        // The inner group's dedent is deeper than the unclosed group's opener line.
        assert_eq!(
            groups("{\n    m = {\n        a,\n    b\n    }\n"),
            [
                ("{\n    m = {\n        a,\n    b\n    }", Closer::Missing),
                ("{\n        a,\n    b\n    }", Closer::Matching),
            ]
        );
    }

    #[test]
    fn a_stray_closer_ending_an_unclosed_group_is_its_mistyped_closer() {
        assert_eq!(
            groups("{\n    if (a) { b ]\n}"),
            [
                ("{\n    if (a) { b ]\n}", Closer::Matching),
                ("(a)", Closer::Matching),
                ("{ b ]", Closer::Mistyped),
            ]
        );
        assert_eq!(
            groups("{\n    a\n    )"),
            [("{\n    a\n    )", Closer::Mistyped)]
        );
        assert_eq!(groups("{\n    a\n)"), [("{\n    a\n)", Closer::Mistyped)]);
    }

    #[test]
    fn a_stray_closer_on_the_line_several_groups_end_before_goes_to_the_outermost() {
        // Given to the `[`, the `)` would lie past the end of the `{` around it.
        assert_eq!(
            groups(
                "{ [
    a
)"
            ),
            [
                (
                    "{ [
    a
)",
                    Closer::Mistyped
                ),
                (
                    "[
    a",
                    Closer::Missing
                )
            ]
        );
    }

    #[test]
    fn a_stray_closer_after_the_end_out_of_line_with_the_opener_is_not_its_closer() {
        assert_eq!(
            groups("    {\n        a\n)"),
            [("{\n        a", Closer::Missing)]
        );
    }

    #[test]
    fn a_group_without_indented_contents_ignores_layout() {
        assert_eq!(
            groups("{\nlet a = 1;\nlet b = 2;"),
            [("{\nlet a = 1;\nlet b = 2;", Closer::Missing)]
        );
        // Its closer is not taken as late either.
        assert_eq!(
            groups("{\n    if x {\n    a\n}"),
            [
                ("{\n    if x {\n    a\n}", Closer::Missing),
                ("{\n    a\n}", Closer::Matching),
            ]
        );
    }

    #[test]
    fn tokens_an_inner_group_gives_up_can_end_the_group_around_it() {
        assert_eq!(
            groups("{\n    [ a\n    b\nc"),
            [
                ("{\n    [ a\n    b", Closer::Missing),
                ("[ a", Closer::Missing)
            ]
        );
    }
}
