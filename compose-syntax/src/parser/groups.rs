//! The delimiter groups of an input, matched before it is parsed.
//!
//! A group is an opener, `(`, `[`, or `{`, and the tokens up to where the group ends.
//! [`Groups`] assigns every opener its end before parsing starts, so the parser can
//! bound each group whatever its contents turn out to be (ADR 0038). `<` and `>` open
//! no group, because `<` is also a comparison.
//!
//! Openers and closers are matched by nesting first. A closer that does not match the
//! innermost open group is its mistyped closer when the next closer at its level on its
//! line matches the group around it and not the innermost group, as the `)` in
//! `f({ a ), b)`. Otherwise a closer that matches an opener further out closes that
//! opener, and the groups between them are unclosed, and a closer that matches no open
//! opener ends no group. Openers still open at the end of the input are unclosed. When nesting leaves no group unclosed, that is the whole answer, so
//! balanced delimiters never depend on indentation.
//!
//! Only around an unclosed group does indentation count, in three repairs:
//!
//! 1. An unclosed group takes the closer of a group of its own kind directly inside it
//!    when the layout says that closer came too late for the inner group: the closer
//!    starts a line indented less than the inner opener's line, or a line at the inner
//!    group's level is indented no deeper than the inner opener's line. Either line must
//!    also be indented no deeper than the outer opener's line. The inner group is then
//!    the unclosed one.
//! 2. An unclosed group ends before the first line at its own level that is indented no
//!    deeper than the line of its opener, and an unclosed `(` or `[` also before a `;` at
//!    its level, since no statement ends directly inside one. Without either it ends where
//!    nesting ended it, before the closer that closed a group around it or at the end of
//!    input.
//! 3. A closer that ends no group is the mistyped closer of an unclosed group when it is
//!    the last token inside that group, or when the group ends before it and it starts a
//!    line indented like the group's opener line.
//!
//! Indentation is the number of whitespace characters that start a line, so a tab
//! counts as one. A group whose contents start on a new line indented no deeper than its
//! opener's line has no layout to read, so repairs 1 and 2 leave it alone.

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

/// Reports whether `kind` closes a group.
const fn is_closer(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::RightParen | SyntaxKind::RightBracket | SyntaxKind::RightBrace
    )
}

impl Groups {
    /// Matches the delimiters of the tokens that `lexer` produces from its position on.
    ///
    /// `text` is the input `lexer` reads.
    pub(crate) fn new(text: &str, lexer: Lexer) -> Self {
        let tokens = Token::all(text, lexer);
        let mut ends = match_nesting(&tokens);
        take_late_closers(&tokens, &mut ends);
        end_unclosed_at_dedent(&tokens, &mut ends);
        take_mistyped_closers(&tokens, &mut ends);
        let ends = ends
            .iter()
            .enumerate()
            .filter_map(|(opener, end)| {
                let (at, closer) = (*end)?;
                let end = GroupEnd {
                    at: tokens[at].start,
                    closer,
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
        let mut newline = false;
        let mut indent = None;
        loop {
            let start = lexer.cursor();
            let (kind, _) = lexer.next();
            if kind.is_trivia() || kind == SyntaxKind::Error {
                newline |= lexer.newline();
                continue;
            }
            if newline || indent.is_none() {
                indent = Some(indent_of_line(text, start));
            }
            tokens.push(Token {
                kind,
                start,
                line_start: newline,
                indent: indent.expect("the line's indentation was just measured"),
            });
            newline = false;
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

/// The end of each opener's group, by token index: the index of the token at which the
/// group ends and what stands there. Entries of tokens that are not openers are `None`.
type Ends = Vec<Option<(usize, Closer)>>;

/// Matches openers with closers by nesting.
///
/// The last token is the end of input.
fn match_nesting(tokens: &[Token]) -> Ends {
    let mut ends = vec![None; tokens.len()];
    let end_of_input = tokens.len() - 1;
    let mut open: Vec<usize> = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        if closer_of(token.kind).is_some() {
            open.push(index);
            continue;
        }
        if !is_closer(token.kind) {
            continue;
        }
        if let [.., around, innermost] = open[..]
            && closer_of(tokens[innermost].kind) != Some(token.kind)
            && let Some(next) = next_closer_on_line(tokens, index)
            && closer_of(tokens[around].kind) == Some(next)
            && closer_of(tokens[innermost].kind) != Some(next)
        {
            ends[innermost] = Some((index, Closer::Mistyped));
            open.pop();
            continue;
        }
        let Some(depth) = open
            .iter()
            .rposition(|&opener| closer_of(tokens[opener].kind) == Some(token.kind))
        else {
            // A closer that matches no open opener ends no group.
            continue;
        };
        for opener in open.drain(depth + 1..) {
            ends[opener] = Some((index, Closer::Missing));
        }
        let opener = open.pop().expect("the matched opener is open");
        ends[opener] = Some((index, Closer::Matching));
    }
    for opener in open {
        ends[opener] = Some((end_of_input, Closer::Missing));
    }
    ends
}

/// Returns the kind of the first closer after the token at `index` that is on the same
/// line and closes no opener after `index`.
fn next_closer_on_line(tokens: &[Token], index: usize) -> Option<SyntaxKind> {
    let mut depth = 0usize;
    for token in tokens[index + 1..]
        .iter()
        .take_while(|token| !token.line_start)
    {
        if closer_of(token.kind).is_some() {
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

/// Gives each unclosed group the closer of a group of its kind directly inside it whose
/// closer, by the layout, came too late for that inner group (repair 1).
///
/// Outer groups are repaired first, so an inner group that becomes unclosed is repaired
/// in turn.
fn take_late_closers(tokens: &[Token], ends: &mut Ends) {
    for outer in 0..tokens.len() {
        let Some((end, Closer::Missing)) = ends[outer] else {
            continue;
        };
        let mut index = outer + 1;
        while index < end {
            if tokens[index].kind == tokens[outer].kind
                && let Some((closer, Closer::Matching)) = ends[index]
                && closes_late(tokens, ends, index, closer, tokens[outer].indent)
            {
                ends[outer] = Some((closer, Closer::Matching));
                ends[index] = Some((closer, Closer::Missing));
                break;
            }
            index = after_group(ends, index);
        }
    }
}

/// Reports whether the layout says the group opened at `opener` should have ended before
/// its `closer`, at a line indented no deeper than `outer_indent`.
fn closes_late(
    tokens: &[Token],
    ends: &Ends,
    opener: usize,
    closer: usize,
    outer_indent: usize,
) -> bool {
    if is_unindented(tokens, opener, closer) {
        return false;
    }
    let indent = tokens[opener].indent;
    let dedent = |token: &Token| token.line_start && token.indent <= outer_indent;
    let closing = &tokens[closer];
    if dedent(closing) && closing.indent < indent {
        return true;
    }
    let mut index = opener + 1;
    while index < closer {
        let token = &tokens[index];
        if dedent(token) && token.indent <= indent {
            return true;
        }
        index = after_group(ends, index);
    }
    false
}

/// Ends every unclosed group before the first line at its own level that is indented no
/// deeper than its opener's line, or before a `;` at its level for `(` and `[`
/// (repair 2).
///
/// Inner groups are placed first, so the tokens an inner group gives up count at the
/// level of the group around it.
fn end_unclosed_at_dedent(tokens: &[Token], ends: &mut Ends) {
    for opener in (0..tokens.len()).rev() {
        let Some((end, Closer::Missing)) = ends[opener] else {
            continue;
        };
        let indent = tokens[opener].indent;
        let layout = !is_unindented(tokens, opener, end);
        // No statement ends directly inside parentheses or brackets.
        let ends_at_semicolon = tokens[opener].kind != SyntaxKind::LeftBrace;
        let mut index = opener + 1;
        while index < end {
            let token = &tokens[index];
            if (layout && token.line_start && token.indent <= indent)
                || (ends_at_semicolon && token.kind == SyntaxKind::Semicolon)
            {
                ends[opener] = Some((index, Closer::Missing));
                break;
            }
            index = after_group(ends, index);
        }
    }
}

/// Gives each unclosed group a closer that ends no group as its mistyped closer, when
/// the closer is the group's last token or starts the line the group ends before at the
/// opener line's indentation (repair 3).
///
/// Inner groups are repaired first, so a closer goes to the innermost group it fits.
fn take_mistyped_closers(tokens: &[Token], ends: &mut Ends) {
    let mut claimed = vec![false; tokens.len()];
    for (at, closer) in ends.iter().flatten() {
        claimed[*at] |= *closer != Closer::Missing;
    }
    let stray = |claimed: &[bool], index: usize| is_closer(tokens[index].kind) && !claimed[index];
    for opener in (0..tokens.len()).rev() {
        let Some((end, Closer::Missing)) = ends[opener] else {
            continue;
        };
        let closer = if end > opener + 1 && stray(&claimed, end - 1) {
            end - 1
        } else if stray(&claimed, end)
            && tokens[end].line_start
            && tokens[end].indent == tokens[opener].indent
        {
            end
        } else {
            continue;
        };
        ends[opener] = Some((closer, Closer::Mistyped));
        claimed[closer] = true;
    }
}

/// Reports whether the group opened at `opener` and ending at `end` has contents whose
/// first line is indented no deeper than the opener's line.
///
/// The layout of such a group says nothing about where it ends, so no repair reads it.
fn is_unindented(tokens: &[Token], opener: usize, end: usize) -> bool {
    let first = opener + 1;
    first < end && tokens[first].line_start && tokens[first].indent <= tokens[opener].indent
}

/// Returns the index of the token after the one at `index`, or after its whole group when
/// it is an opener.
fn after_group(ends: &Ends, index: usize) -> usize {
    match ends[index] {
        None => index + 1,
        Some((end, Closer::Missing)) => end,
        Some((end, _)) => end + 1,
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
