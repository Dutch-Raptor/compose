//! The loop primitive that every repeating grammar rule goes through.

use crate::parser::Parser;
use crate::set::SyntaxSet;

/// Drives a repeating grammar rule so that it always terminates.
///
/// A rule loops with `while repeat.next(p) { … }`. Each call measures whether the previous
/// element moved the parser. When it did not, no element can start at the current token,
/// so the loop consumes that token, reporting it as unexpected unless an error is already
/// reported at this position. Every iteration therefore starts at a later position or
/// the loop stops, whatever its elements do.
///
/// See ADR 0033.
pub(crate) struct Repeat {
    /// Tokens at which the loop stops; the end of input always stops it.
    stop: SyntaxSet,
    /// What an element is, for the error reported when a token starts none.
    expected: &'static str,
    /// Parser position at which the previous element began.
    previous: Option<usize>,
}

impl Repeat {
    /// Creates a loop that stops at `stop` and reports skipped tokens as not `expected`.
    pub(crate) fn new(stop: SyntaxSet, expected: &'static str) -> Self {
        Self {
            stop,
            expected,
            previous: None,
        }
    }

    /// Returns whether another element starts at the current position.
    ///
    /// Before returning, it consumes any token that the previous element left in place
    /// without progress.
    pub(crate) fn next(&mut self, p: &mut Parser) -> bool {
        loop {
            if p.end() || p.at_set(self.stop) {
                return false;
            }

            let position = p.token.start;
            if self.previous != Some(position) {
                self.previous = Some(position);
                return true;
            }

            p.skip_unexpected(self.expected);
        }
    }
}
