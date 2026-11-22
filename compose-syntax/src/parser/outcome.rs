//! Outcomes that grammar rules report to the rules that call them.
//!
//! A rule records where it began with [`Parser::start`] and reports what it did with
//! [`Parser::finish`]. The parser derives the outcome from its own position and error
//! sequence rather than letting the rule choose it, so a rule cannot claim progress it
//! did not make. See ADR 0033.

use crate::parser::{Marker, Parser};

/// Proof that a rule consumed input.
///
/// Only [`Parser::finish`] constructs it, so grammar rules cannot report progress
/// directly.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Progress(());

/// What one grammar rule did.
#[must_use = "callers decide from the outcome whether the rule consumed input"]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Parsed {
    /// The rule consumed input and reported no error.
    Complete(Progress),
    /// The rule consumed input and reported at least one error.
    Recovered(Progress),
    /// The rule consumed nothing and reported nothing.
    Absent,
    /// The rule consumed nothing but reported an error at the current position.
    Missing,
}

impl Parsed {
    /// Returns whether the rule consumed input.
    pub(crate) fn progressed(self) -> bool {
        matches!(self, Self::Complete(_) | Self::Recovered(_))
    }
}

/// Where a grammar rule began.
///
/// [`Parser::finish`] consumes it to derive the rule's [`Parsed`] outcome. It is neither
/// `Copy` nor `Clone`, so each start yields at most one outcome; [`Parser::wrap`] borrows
/// it, so a rule may wrap several times before finishing.
#[must_use = "finish the rule with `Parser::finish` to report its outcome"]
#[derive(Debug)]
pub(crate) struct Start {
    /// Node index at which the rule's first token will be placed.
    marker: Marker,
    /// Parser position when the rule began.
    position: usize,
    /// Parser error sequence number when the rule began.
    errors: usize,
}

impl From<&Start> for Marker {
    fn from(start: &Start) -> Self {
        start.marker
    }
}

impl Parser<'_> {
    /// Records the start of a grammar rule at the current position.
    pub(crate) fn start(&self) -> Start {
        Start {
            marker: self.marker(),
            position: self.token.start,
            errors: self.errors_reported,
        }
    }

    /// Derives the outcome of the rule that began at `start`.
    ///
    /// The rule progressed if the parser position moved, and recovered or went missing
    /// if any error was reported since, including one merged into an earlier error.
    pub(crate) fn finish(&self, start: Start) -> Parsed {
        let progressed = self.token.start != start.position;
        let reported = self.errors_reported != start.errors;
        match (progressed, reported) {
            (true, false) => Parsed::Complete(Progress(())),
            (true, true) => Parsed::Recovered(Progress(())),
            (false, false) => Parsed::Absent,
            (false, true) => Parsed::Missing,
        }
    }
}
