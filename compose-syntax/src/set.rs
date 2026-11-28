//! Compact constant sets of [`SyntaxKind`](crate::SyntaxKind) values.

use crate::kind::SyntaxKind;

#[derive(Debug, Default, Copy, Clone, PartialEq, Eq)]
/// Compact, const-constructible set of [`SyntaxKind`] values.
pub struct SyntaxSet([u64; BANKS]);

type Bank = u64;
const BANKS: usize = 4;
const BANK_SIZE: usize = 64;
const CAPACITY: usize = BANKS * BANK_SIZE;

impl SyntaxSet {
    /// Creates an empty set.
    pub const fn new() -> Self {
        Self([0; BANKS])
    }

    /// Returns this set with `kind` included.
    pub const fn add(mut self, kind: SyntaxKind) -> Self {
        let (bank, bit) = Self::loc(kind);

        self.0[bank] |= bit;
        self
    }

    const fn loc(kind: SyntaxKind) -> (usize, Bank) {
        assert!((kind as usize) < CAPACITY);
        let bank = kind as usize / BANK_SIZE;
        let bit = 1 << (kind as Bank % BANK_SIZE as Bank);
        (bank, bit)
    }

    /// Returns the union of this set and `other`.
    pub const fn union(mut self, other: Self) -> Self {
        let mut i = 0;
        while i < BANKS {
            self.0[i] |= other.0[i];
            i += 1;
        }
        self
    }

    /// Returns the kinds of this set that do not belong to `other`.
    pub const fn without(mut self, other: Self) -> Self {
        let mut i = 0;
        while i < BANKS {
            self.0[i] &= !other.0[i];
            i += 1;
        }
        self
    }

    /// Returns the kinds that belong to both this set and `other`.
    pub const fn intersect(mut self, other: Self) -> Self {
        let mut i = 0;
        while i < BANKS {
            self.0[i] &= other.0[i];
            i += 1;
        }
        self
    }

    /// Returns whether `kind` belongs to the set.
    pub const fn contains(self, kind: SyntaxKind) -> bool {
        let (bank, bit) = Self::loc(kind);
        (self.0[bank] & bit) != 0
    }
}

macro_rules! syntax_set {
    ($($kind:ident),* $(,)?) => {{
        const SET: crate::set::SyntaxSet = crate::set::SyntaxSet::new()
        $(.add(crate::kind::SyntaxKind:: $kind))*;
        SET
    }}
}

pub(crate) use syntax_set;

pub const STMT: SyntaxSet = syntax_set![LetKW].union(ATOMIC_EXPR);

pub const UNARY_OP: SyntaxSet = syntax_set![Plus, Minus, Bang, Tilde, Star];

pub const ASSIGN_OP: SyntaxSet = syntax_set![
    Eq,
    MinusEq,
    PlusEq,
    StarEq,
    SlashEq,
    AmpersandEq,
    HatEq,
    PipeEq,
];

pub const MODULE_ITEMS: SyntaxSet = syntax_set![
    PubKW,
    ModKW,
    UseKW,
    InterfaceKW,
    FnKW,
    ClassKW,
    ExtensionKW,
    ImplKW,
];

pub const ATOMIC_EXPR: SyntaxSet = syntax_set![
    Lt,
    Ident,
    LeftBrace,
    LeftBracket,
    LeftParen,
    IfKW,
    WhileKW,
    LoopKW,
    ForKW,
    BreakKW,
    ContinueKW,
    ImportKW,
    ReturnKW,
    Unit,
    Int,
    Float,
    Str,
    Bool,
    Hash,
];

pub const EXPR: SyntaxSet = ATOMIC_EXPR.union(UNARY_OP);

/// Tokens that end a construct for an enclosing rule; see [`SyntaxKind::is_terminator`].
pub const TERMINATOR: SyntaxSet =
    syntax_set![End, Semicolon, RightBrace, RightParen, RightBracket, Gt];

/// Tokens that start or end a statement and never occur inside an expression.
///
/// Every statement list adds them to the recovery set of its statements, so a broken
/// expression stops at them instead of consuming the next statement.
pub const STATEMENT_ANCHORS: SyntaxSet = syntax_set![Semicolon, LetKW, FnKW, PubKW];

/// Anchors that a rule around the current one can use only at the start of a line.
///
/// On the same line a stray `let` is more likely a typo than the next statement, so it
/// is consumed as an error instead of ending the rule.
pub const LINE_ANCHORS: SyntaxSet = syntax_set![LetKW, FnKW, PubKW];

/// What a group or a list keeps from the recovery set of the rules around it.
///
/// Anchors stay, because nothing inside can run past them. The separators of the rules
/// around are dropped: inside a group, an outer `,` cannot be reached without first
/// passing the group's end, and an element of a list ends at its own separator first.
/// Closers need no entry, since a group's end reads as the end of input.
pub const GROUP_KEEP: SyntaxSet = STATEMENT_ANCHORS.union(syntax_set![End]);

pub const PATTERN_LEAF: SyntaxSet = syntax_set![Underscore, Ident, Int, Float, Str, Bool,];

pub const LITERAL: SyntaxSet = syntax_set![Int, Float, Str, Bool];

pub const PATTERN: SyntaxSet =
    syntax_set![LeftBrace, LeftParen, LeftBracket, Underscore, Ident,].union(LITERAL);

pub const DESTRUCTURING_ITEM: SyntaxSet = PATTERN.add(SyntaxKind::Dots);

#[cfg(test)]
mod tests {
    use super::{BANKS, SyntaxSet};
    use crate::kind::SyntaxKind;

    // Include both sides of each populated bank boundary and kinds with the
    // same bit position in different banks.
    const KINDS: &[SyntaxKind] = &[
        SyntaxKind::Amp,
        SyntaxKind::AmpAmp,
        SyntaxKind::Lt,
        SyntaxKind::LtEq,
        SyntaxKind::Minus,
        SyntaxKind::ClassLiteral,
        SyntaxKind::ClassLiteralField,
        SyntaxKind::ImplKW,
        SyntaxKind::UseTreePath,
    ];

    fn assert_members(set: SyntaxSet, expected: &[SyntaxKind]) {
        for &kind in expected {
            assert!(set.contains(kind), "missing member {kind:?}");
        }
        // Every expected member is present; counting all banks rules out any
        // additional members, including bits outside the sampled kinds.
        let member_count: usize = set.0.iter().map(|bank| bank.count_ones() as usize).sum();
        assert_eq!(member_count, expected.len(), "unexpected extra members");
    }

    #[test]
    fn new_and_default_are_empty() {
        assert_eq!(SyntaxSet::new().0, [0; BANKS]);
        assert_eq!(SyntaxSet::default().0, [0; BANKS]);
    }

    #[test]
    fn singletons_do_not_alias_across_bank_boundaries() {
        for &kind in KINDS {
            assert_members(SyntaxSet::new().add(kind), &[kind]);
        }
    }

    #[test]
    fn add_preserves_members_and_is_idempotent() {
        let mut set = SyntaxSet::new();
        for (index, &kind) in KINDS.iter().enumerate() {
            let previous = set;
            set = set.add(kind).add(kind);
            assert_members(previous, &KINDS[..index]);
            assert_members(set, &KINDS[..=index]);
        }
    }

    #[test]
    fn union_combines_overlapping_sets_across_banks() {
        let left = syntax_set![Amp, Lt, LtEq, ClassLiteralField];
        let right = syntax_set![Amp, Minus, ClassLiteral, UseTreePath];
        let expected = [
            SyntaxKind::Amp,
            SyntaxKind::Lt,
            SyntaxKind::LtEq,
            SyntaxKind::Minus,
            SyntaxKind::ClassLiteral,
            SyntaxKind::ClassLiteralField,
            SyntaxKind::UseTreePath,
        ];

        assert_members(left.union(right), &expected);
        assert_members(right.union(left), &expected);
        assert_members(
            left.union(left),
            &[
                SyntaxKind::Amp,
                SyntaxKind::Lt,
                SyntaxKind::LtEq,
                SyntaxKind::ClassLiteralField,
            ],
        );
        assert_members(
            left,
            &[
                SyntaxKind::Amp,
                SyntaxKind::Lt,
                SyntaxKind::LtEq,
                SyntaxKind::ClassLiteralField,
            ],
        );
        assert_members(
            right,
            &[
                SyntaxKind::Amp,
                SyntaxKind::Minus,
                SyntaxKind::ClassLiteral,
                SyntaxKind::UseTreePath,
            ],
        );
    }

    #[test]
    fn empty_set_is_union_identity() {
        let set = syntax_set![Amp, LtEq, ClassLiteralField];
        let expected = [
            SyntaxKind::Amp,
            SyntaxKind::LtEq,
            SyntaxKind::ClassLiteralField,
        ];
        assert_members(set.union(SyntaxSet::new()), &expected);
        assert_members(SyntaxSet::new().union(set), &expected);
        assert_members(SyntaxSet::new().union(SyntaxSet::new()), &[]);
    }

    #[test]
    fn operations_and_macro_work_in_const_contexts() {
        const EMPTY: SyntaxSet = syntax_set![];
        const SET: SyntaxSet =
            EMPTY
                .add(SyntaxKind::Amp)
                .union(syntax_set![LtEq, ClassLiteralField, UseTreePath,]);
        assert_members(EMPTY, &[]);
        assert_members(
            SET,
            &[
                SyntaxKind::Amp,
                SyntaxKind::LtEq,
                SyntaxKind::ClassLiteralField,
                SyntaxKind::UseTreePath,
            ],
        );
        assert!(!SET.contains(SyntaxKind::ImplKW));
    }
}
