//! Non-consuming token scans used to disambiguate nested grammar forms.

use crate::set::SyntaxSet;
use crate::{Lexer, SyntaxKind, SyntaxNode};
use ecow::{EcoString, eco_format};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
/// Opening or closing grouping delimiter tracked by [`Scanner`].
pub enum Delimiter {
    /// `(` token.
    LeftParen,
    /// `)` token.
    RightParen,
    /// `{` token.
    LeftBrace,
    /// `}` token.
    RightBrace,
    /// `[` token.
    LeftBracket,
    /// `]` token.
    RightBracket,
}

impl Delimiter {
    /// Returns whether this is an opening delimiter.
    pub fn is_opening(self) -> bool {
        matches!(
            self,
            Delimiter::LeftParen | Delimiter::LeftBrace | Delimiter::LeftBracket
        )
    }

    /// Returns whether this is a closing delimiter.
    pub fn is_closing(self) -> bool {
        matches!(
            self,
            Delimiter::RightParen | Delimiter::RightBrace | Delimiter::RightBracket
        )
    }

    /// Returns the corresponding opening or closing delimiter.
    pub fn matching(self) -> Delimiter {
        match self {
            Delimiter::LeftParen => Delimiter::RightParen,
            Delimiter::LeftBrace => Delimiter::RightBrace,
            Delimiter::LeftBracket => Delimiter::RightBracket,
            Delimiter::RightParen => Delimiter::LeftParen,
            Delimiter::RightBrace => Delimiter::LeftBrace,
            Delimiter::RightBracket => Delimiter::LeftBracket,
        }
    }

    /// Converts a delimiter token kind, returning `None` for other kinds.
    pub fn from_kind(kind: SyntaxKind) -> Option<Self> {
        match kind {
            SyntaxKind::LeftParen => Some(Delimiter::LeftParen),
            SyntaxKind::RightParen => Some(Delimiter::RightParen),
            SyntaxKind::LeftBrace => Some(Delimiter::LeftBrace),
            SyntaxKind::RightBrace => Some(Delimiter::RightBrace),
            SyntaxKind::LeftBracket => Some(Delimiter::LeftBracket),
            SyntaxKind::RightBracket => Some(Delimiter::RightBracket),
            _ => None,
        }
    }
}

#[derive(Debug, Clone)]
/// Trivia-skipping token scanner that maintains delimiter nesting.
pub struct Scanner<'a> {
    lexer: Lexer<'a>,
    delimiters: Vec<Delimiter>,
    /// Byte offset at which the scan ends as if at the end of input, if any.
    limit: Option<usize>,
}

/// Predicate decision used by [`Scanner::scan_until`].
pub enum ScanResult {
    /// The current token is a match
    Match,
    /// The current token is not a match, but the scanner should continue scanning.
    Continue,
    /// The scanner should stop scanning.
    BreakScan,
}

impl<'a> Scanner<'a> {
    /// Wraps a lexer with an initially empty delimiter stack.
    pub fn new(lexer: Lexer<'a>) -> Self {
        Self {
            lexer,
            delimiters: Vec::new(),
            limit: None,
        }
    }

    /// Ends the scan at the token that starts at or after byte offset `limit`.
    pub fn with_limit(mut self, limit: usize) -> Self {
        self.limit = Some(limit);
        self
    }

    /// Positions the scanner at a UTF-8 byte offset in the lexer's source.
    pub fn with_offset(mut self, byte_index: usize) -> Self {
        self.lexer.jump(byte_index);
        self
    }

    /// Records a consumed opening delimiter.
    pub fn enter(&mut self, delimiter: Delimiter) {
        self.delimiters.push(delimiter);
    }

    /// Consumes a matching closing delimiter from the nesting stack.
    pub fn exit(&mut self, delimiter: Delimiter) -> Result<(), EcoString> {
        if self.delimiters.last() != Some(&delimiter.matching()) {
            return Err(eco_format!(
                "unmatched delimiters, closed a {:?}, for opening {:?}",
                delimiter,
                self.delimiters.last()
            ));
        }
        self.delimiters.pop();
        Ok(())
    }

    /// Peeks whether the next raw lexer token has `syntax_kind`.
    ///
    /// A token at or after the limit is the end of input.
    pub fn at(&self, syntax_kind: SyntaxKind) -> bool {
        let mut lexer = self.lexer.clone();
        let start = lexer.cursor();
        let (kind, _) = lexer.next();
        let kind = if self.is_past_limit(start) {
            SyntaxKind::End
        } else {
            kind
        };
        kind == syntax_kind
    }

    /// Reports whether a token starting at byte offset `start` lies at or after the limit.
    fn is_past_limit(&self, start: usize) -> bool {
        self.limit.is_some_and(|limit| start >= limit)
    }

    /// Reports whether `expected_kind` occurs at the current delimiter depth.
    ///
    /// Tokens nested inside another delimiter pair are ignored.
    pub fn level_contains_kind(&mut self, expected_kind: SyntaxKind) -> Result<bool, EcoString> {
        self.find_in_matching_delims(expected_kind)
            .map(|opt| opt.is_some())
    }

    pub(crate) fn find_in_matching_delims(
        &mut self,
        expected_kind: SyntaxKind,
    ) -> Result<Option<SyntaxNode>, EcoString> {
        self.find_set_in_matching_delims(SyntaxSet::new().add(expected_kind))
    }

    pub(crate) fn find_set_in_matching_delims(
        &mut self,
        expected_kinds: SyntaxSet,
    ) -> Result<Option<SyntaxNode>, EcoString> {
        let current_level = self.delimiters.len();

        self.scan_until(|delim_stack, node| {
            if delim_stack.len() < current_level {
                return ScanResult::BreakScan;
            }
            if delim_stack.len() == current_level && expected_kinds.contains(node.kind()) {
                ScanResult::Match
            } else {
                ScanResult::Continue
            }
        })
    }

    /// Scans non-trivia tokens until `predicate` matches or requests a stop.
    ///
    /// The predicate observes the delimiter stack after processing each token.
    pub fn scan_until(
        &mut self,
        predicate: impl Fn(&[Delimiter], &SyntaxNode) -> ScanResult,
    ) -> Result<Option<SyntaxNode>, EcoString> {
        while let Some(node) = self.next()? {
            match predicate(&self.delimiters, &node) {
                ScanResult::Match => return Ok(Some(node)),
                ScanResult::Continue => continue,
                ScanResult::BreakScan => break,
            }
        }
        Ok(None)
    }

    /// Returns the next non-trivia token while validating delimiter balance.
    ///
    /// Returns `None` at the end of input or at the limit.
    pub fn next(&mut self) -> Result<Option<SyntaxNode>, EcoString> {
        loop {
            let start = self.lexer.cursor();
            let (kind, node) = self.lexer.next();
            if kind.is_trivia() {
                continue;
            }

            if kind == SyntaxKind::End || self.is_past_limit(start) {
                return Ok(None);
            }

            if let Some(delimiter) = Delimiter::from_kind(node.kind()) {
                if delimiter.is_opening() {
                    self.enter(delimiter);
                }
                if delimiter.is_closing() {
                    self.exit(delimiter)?;
                }
            }
            return Ok(Some(node));
        }
    }

    /// Consumes `delim` and records it as the scanner's current delimiter.
    ///
    /// Panics if the current token is not that delimiter.
    pub(crate) fn with_assert_consumed_delimiter(mut self, delim: Delimiter) -> Self {
        match self.next() {
            Ok(Some(node)) if Delimiter::from_kind(node.kind()) == Some(delim) => self,
            Ok(Some(node)) => panic!("Node `{:?}` was not `{delim:?}`", node.kind()),
            Ok(None) => panic!("No node to consume"),
            Err(e) => panic!("Failed to consume a node: {e}"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::FileId;

    fn from_str(code: &str) -> Scanner<'_> {
        let lexer = Lexer::new(code, FileId::new("main.cmps"));
        Scanner::new(lexer)
    }

    #[test]
    fn test_contains_kind() {
        let mut scanner = from_str("a, b, c => a + b + c }");

        scanner.enter(Delimiter::LeftBrace);
        assert!(
            scanner
                .clone()
                .level_contains_kind(SyntaxKind::Arrow)
                .unwrap()
        );
        assert!(
            !scanner
                .clone()
                .level_contains_kind(SyntaxKind::Dots)
                .unwrap()
        );
    }

    #[test]
    fn contains_kind_skips_nested() {
        let mut scanner = from_str("a = { a => a + 2 }, b = (2 + 4), c = [1,2,3] => a(b) }");

        scanner.enter(Delimiter::LeftBrace);
        assert!(
            scanner
                .clone()
                .level_contains_kind(SyntaxKind::Arrow)
                .unwrap()
        );
        assert!(
            !scanner
                .clone()
                .level_contains_kind(SyntaxKind::Int)
                .unwrap()
        );

        let mut s = from_str("{ { { => } } } }");
        s.enter(Delimiter::LeftBrace);
        assert!(!s.level_contains_kind(SyntaxKind::Arrow).unwrap());
    }

    #[test]
    fn a_limit_ends_the_scan_like_the_end_of_input() {
        let code = "a => b} c => d";
        let limit = code.find('}').expect("the code has a closer");
        let mut s = from_str(code).with_limit(limit);
        assert!(
            !s.clone()
                .level_contains_kind(SyntaxKind::RightBrace)
                .unwrap()
        );
        for _ in 0..3 {
            assert!(s.next().unwrap().is_some());
        }
        assert!(s.at(SyntaxKind::End));
        assert!(s.next().unwrap().is_none());
    }
}
