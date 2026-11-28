//! Recovery-capable recursive-descent parsing and concrete-tree construction.
//!
//! Grammar modules operate on [`Parser`], while this module owns token movement,
//! markers, delimiter recovery, and the public whole-module/body entry points.

mod classes;
mod control_flow;
mod expressions;
mod extensions;
mod funcs;
mod groups;
mod implementations;
mod interfaces;
mod items;
mod outcome;
mod pattern;
mod repeat;
mod statements;
mod ty;

pub(crate) use outcome::Parsed;
pub(crate) use repeat::{Repeat, Separator};

use crate::file::FileId;
use crate::kind::SyntaxKind;
use crate::node::{SyntaxErrorSeverity, SyntaxNode};
use crate::parser::groups::{Closer, GroupEnd, Groups, closer_of};
use crate::parser::items::module_contents;
use crate::scanner::Scanner;
use crate::set::{GROUP_KEEP, SyntaxSet, syntax_set};
use crate::{Lexer, Span, SyntaxError};
use compose_utils::trace_log;
use ecow::{EcoString, eco_format};
use expressions::err_unclosed_delim;
use std::ops::{DerefMut, Index, Range};

/// Represents the context in which an expression is being parsed.
///
/// This affects whether certain constructs (like closures or assignments)
/// are valid. Used to disambiguate grammar cases during parsing.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ExprContext {
    /// Regular expression context. Most expression forms are allowed.
    Expr,

    /// Atomic expression context. Disallows parsing of certain constructs
    /// like closures or binary operations. Typically used for expression
    /// heads or in disambiguation scenarios.
    AtomicExpr,

    /// Statement context. Used at the top level of a statement to allow
    /// constructs like assignments or let-bindings that are not valid in
    /// pure expression contexts.
    Statement,
}

impl ExprContext {
    /// Returns true if this context allows parsing a full expression.
    ///
    /// This includes both `Expr` and `AtomicExpr` contexts, but excludes
    /// `Statement`, which is expected to handle its own expression cases.
    fn is_expr(&self) -> bool {
        match self {
            ExprContext::Expr => true,
            ExprContext::AtomicExpr => true,
            ExprContext::Statement => false,
        }
    }

    /// Returns true if this context requires atomic (non-composite) expressions.
    ///
    /// This is typically used to suppress recursive constructs like closures,
    /// binary expressions, or grouping in places like destructuring patterns.
    fn is_atomic(&self) -> bool {
        match self {
            ExprContext::Expr => false,
            ExprContext::AtomicExpr => true,
            ExprContext::Statement => false,
        }
    }

    /// Converts this context to an expression context (used for sub-expressions).
    ///
    /// If currently in `Statement`, it downgrades to `Expr` to parse an inner
    /// expression. Otherwise, it preserves the current context.
    fn to_expr(self) -> ExprContext {
        match self {
            ExprContext::Expr => ExprContext::Expr,
            ExprContext::AtomicExpr => ExprContext::AtomicExpr,
            ExprContext::Statement => ExprContext::Expr,
        }
    }
}

/// Parse a complete module containing static items. Executable statements
/// belong in function/method bodies. Recovery retains all authored input.
pub fn parse(text: &str, file_id: FileId) -> SyntaxNode {
    parse_with_offset(text, file_id, 0)
}

/// Parse complete function-body contents using the ordinary body grammar.
/// Unlike module source, a body fragment can contain executable statements.
pub fn parse_body(text: &str, file_id: FileId) -> SyntaxNode {
    let mut p = Parser::new(text, 0, file_id);
    statements::code(&mut p);
    p.finish_into(SyntaxKind::Code)
}

/// Parse a module with absolute source offsets for its lexer spans.
pub fn parse_with_offset(text: &str, file_id: FileId, offset: usize) -> SyntaxNode {
    let mut p = Parser::new(text, offset, file_id);

    module_contents(&mut p);

    p.finish_into(SyntaxKind::ModuleContents)
}

impl Index<Marker> for Parser<'_> {
    type Output = SyntaxNode;

    fn index(&self, index: Marker) -> &Self::Output {
        &self.nodes[index.0]
    }
}

/// A recursive-descent parser for Compose syntax.
///
/// This parser constructs a concrete syntax tree (CST) from a stream of tokens
/// produced by the lexer. The resulting CST is stored as a flat list of [`SyntaxNode`]s,
/// but supports a hierarchical structure via `InnerNode`s, which groups
/// child nodes under a parent [`SyntaxKind`].
///
/// # Design
///
/// - **Fault-tolerant:** Instead of failing on invalid input, the parser emits
///   `InnerNode` entries and continues parsing, making it robust in
///   interactive environments.
/// - **Flat representation with nesting:** While all nodes are stored in a flat
///   `Vec<SyntaxNode>`, hierarchical structure is expressed through `SyntaxNode::Inner`,
///   which wraps a contiguous range of child nodes.
/// - **Lazy AST:** The CST nodes contain enough information to construct the AST
///   on demand, deferring costly semantic interpretation until needed.
/// - **Forward recovery:** Invalid tokens are retained or skipped to explicit
///   recovery boundaries without rewinding already-produced syntax.
/// - **Bounded groups:** A rule enters a `(`, `[`, or `{` group with [`Parser::open`]
///   and leaves it with [`Parser::close`]. Inside, the token where the group ends reads
///   as [`SyntaxKind::End`], so no rule or skip inside a group can consume past it.
///   Where each group ends is decided before parsing, by its delimiters and, only when
///   they do not balance, by indentation (ADR 0038).
///
/// # Fields
///
/// - `text`: The original source text being parsed.
/// - `lexer`: The tokenizer that produces a stream of tokens from the input text.
/// - `token`: The current token the parser is examining.
/// - `nodes`: The flat list of syntax nodes making up the CST. Includes nested
///   structures via `SyntaxNode::Inner` and error recovery via `SyntaxNode::Error`.
#[derive(Debug)]
pub struct Parser<'s> {
    /// The full source text being parsed.
    text: &'s str,

    /// The lexer that tokenizes the input text on demand.
    lexer: Lexer<'s>,

    /// The current token being examined by the parser.
    pub(crate) token: Token,

    /// The list of syntax nodes produced during parsing.
    ///
    /// This includes both well-formed constructs and `SyntaxNode::Error` entries
    /// for malformed or incomplete input. Nesting is expressed using
    /// `SyntaxNode::Inner`, which groups a contiguous sequence of child nodes.
    pub(crate) nodes: Vec<SyntaxNode>,

    /// Number of nodes created so far, including nodes later wrapped or replaced.
    ///
    /// Debug builds check it against [`Parser::node_budget`] so that a rule which repeats
    /// without consuming input fails inside the test that triggered it instead of
    /// exhausting memory.
    nodes_created: usize,

    /// Parser position of the most recent error that consumed no input.
    ///
    /// A later error at the same position merges into that error instead of adding a
    /// node, so a rule that keeps failing without consuming cannot grow the tree.
    last_error_at: Option<usize>,

    /// Receives builder calls for an error that merged into an earlier one.
    ///
    /// Merged errors keep only their message, as a note on the earlier error; hints and
    /// labels added afterwards land here and are dropped.
    merged_error: SyntaxError,

    /// Number of errors reported so far, including merged ones.
    ///
    /// [`Parser::finish`] compares it with a rule's start to tell whether the rule reported
    /// an error. Lexer errors are not counted.
    errors_reported: usize,

    /// Tokens that a rule enclosing the current one can use.
    ///
    /// A rule that cannot continue stops at such a token instead of consuming it, and a
    /// list stops instead of skipping it. [`Repeat`] scopes it per element; see
    /// [`Parser::recovering`].
    recovery: SyntaxSet,

    /// Where every delimiter group of the input ends.
    groups: Groups,

    /// The groups the parser is inside, innermost last.
    ///
    /// The token at the innermost group's end reads as [`SyntaxKind::End`].
    open_groups: Vec<OpenGroup>,
}

/// A delimiter group the parser has entered and not yet left.
#[derive(Debug)]
struct OpenGroup {
    /// The opener's span, which an unclosed-delimiter error points at.
    opener: Span,
    /// The closer that matches the opener.
    closer: SyntaxKind,
    end: GroupEnd,
    /// The recovery set around the group, restored when it closes.
    recovery: SyntaxSet,
}

/// A delimiter group a rule has entered with [`Parser::open`].
///
/// The rule closes it with [`Parser::close`], which is the only way to leave the group:
/// inside it the parser reads the token at the group's end as the end of input.
#[must_use = "the rule that opens a group closes it with `Parser::close`"]
#[derive(Debug)]
pub(crate) struct Group {
    /// Number of groups open once this one was entered.
    depth: usize,
}

// Error related methods
impl<'s> Parser<'s> {
    /// Asserts that the current token is of the expected kind and consumes it.
    ///
    /// Panics if the current token does not match `kind`. Use for invariant assumptions.
    #[track_caller]
    pub(crate) fn assert(&mut self, kind: SyntaxKind) {
        assert_eq!(
            self.current(),
            kind,
            "Expected {:?} at {:?}",
            kind,
            self.token.node
        );
        self.eat();
    }

    /// Reports an error just after the previous node, without consuming input.
    ///
    /// The error carries no source text. An error already reported at this position
    /// absorbs it as a note.
    pub(crate) fn insert_error_before(
        &mut self,
        message: impl Into<EcoString>,
    ) -> &mut SyntaxError {
        let span = match self.last_node() {
            Some(node) => node.span().after(),
            None => self.token.node.span(),
        };
        self.report_here(SyntaxError::new(message.into(), span))
    }

    /// Reports an error at the current token, without consuming it.
    ///
    /// The error carries no source text; the token stays in place for an enclosing rule to
    /// consume. An error already reported at this position absorbs it as a note.
    pub(crate) fn insert_error_here(&mut self, message: impl Into<EcoString>) -> &mut SyntaxError {
        let span = self.token.node.span();
        self.report_here(SyntaxError::new(message.into(), span))
    }

    /// Reports an error about an earlier span at the current position.
    ///
    /// The error carries no source text, because that text is already in the tree, so it
    /// does not extend the span of the node that wraps it.
    pub(crate) fn insert_error_at(
        &mut self,
        span: Span,
        message: impl Into<EcoString>,
    ) -> &mut SyntaxError {
        self.insert_error_node(SyntaxError::new(message.into(), span), "")
    }

    /// Reports an error that consumes no input at the current position.
    ///
    /// Only the first error at a position becomes a node; later ones are appended to it as
    /// notes. A warning at the position does not absorb an error.
    fn report_here(&mut self, error: SyntaxError) -> &mut SyntaxError {
        let position = self.token.start;
        if self.last_error_at == Some(position)
            && let Some(existing) = self.error_here_mut()
        {
            trace_log!("merging error: {:?}", error);
            if existing.message != error.message && !existing.notes.contains(&error.message) {
                existing.with_note(error.message.clone());
            }
            self.merged_error = error;
            self.errors_reported += 1;
            // A merge creates no node but is still reported work, so a rule that keeps
            // failing at one position exhausts the budget instead of looping forever.
            self.count_nodes(1);
            return &mut self.merged_error;
        }

        self.last_error_at = Some(position);
        self.insert_error_node(error, "")
    }

    /// Returns the error reported at the current position, unless it is a warning.
    ///
    /// The error follows the current token's leading trivia unless a wrap has since moved
    /// it into a node before that trivia.
    fn error_here_mut(&mut self) -> Option<&mut SyntaxError> {
        let error = if self.token.node.kind() == SyntaxKind::Error {
            self.token.node.error_mut()
        } else {
            let trivia = self.token.trivia();
            let (before, after) = self.nodes.split_at_mut(trivia.end);
            let before = &mut before[..trivia.start];
            SyntaxNode::trailing_empty_error_mut(after)
                .or_else(|| SyntaxNode::trailing_empty_error_mut(before))
        };
        error.filter(|error| error.severity == SyntaxErrorSeverity::Error)
    }

    /// Appends an error node at the current position.
    fn insert_error_node(&mut self, error: SyntaxError, text: &str) -> &mut SyntaxError {
        trace_log!("inserting error: {:?}", error);
        self.errors_reported += 1;
        self.nodes.push(SyntaxNode::error(error, text));
        self.count_nodes(1);
        self.nodes
            .last_mut()
            .and_then(SyntaxNode::error_mut)
            .expect("an error node was just appended")
    }

    /// Replaces the node at `at` with an error that keeps its text.
    pub(crate) fn convert_to_error(
        &mut self,
        at: Marker,
        message: impl Into<EcoString>,
    ) -> &mut SyntaxError {
        self.errors_reported += 1;
        self.nodes[at.0].convert_to_error(message)
    }

    /// Replaces the node at `at` with an `expected …, found …` error that keeps its text.
    pub(crate) fn expected_at(&mut self, at: Marker, expected: &str) {
        self.errors_reported += 1;
        self.nodes[at.0].expected(expected);
    }

    /// Replaces the current token with an `expected …, found …` error without consuming it.
    pub(crate) fn current_expected(&mut self, expected: &str) {
        self.errors_reported += 1;
        self.token.node.expected(expected);
        self.last_error_at = Some(self.token.start);
    }

    /// Returns a mutable reference to the error at the given `Marker` if it exists.
    pub(crate) fn err_at(&mut self, at: Marker) -> Option<&mut SyntaxError> {
        self.nodes.get_mut(at.0).and_then(|n| n.error_mut())
    }

    /// Emits a generic `expected ... got ...` syntax error for the current token.
    ///
    /// Example: `expected "Ident", got "Comma"`
    #[track_caller]
    pub(crate) fn expected(&mut self, expected: &str) {
        let kind = self.current();
        self.insert_error_here(eco_format!("expected {expected}, got {kind:?}"));
    }

    /// Reports the current token as unexpected with `message`, consumes it, and optionally
    /// recovers.
    ///
    /// An opener is consumed with its whole group. If `recover_set` is provided, the parser
    /// then skips tokens until it finds a token in the recovery set or reaches the end of
    /// input. At the end of input nothing is consumed and the error is inserted there.
    /// Returns the inserted [SyntaxError].
    pub(crate) fn unexpected(
        &mut self,
        message: impl Into<EcoString>,
        recover_set: Option<SyntaxSet>,
    ) -> &mut SyntaxError {
        let message = match message.into() {
            message if message.is_empty() => eco_format!("unexpected token {:?}", self.current()),
            message => message,
        };
        trace_log!("error_unexpected: {}", message);
        if self.end() {
            // Nothing is left to consume; the error marks where a token was expected.
            return self.insert_error_here(message);
        }
        self.errors_reported += 1;

        // An error already reported at this position stands for this one too; the token is
        // consumed as part of it.
        if self.last_error_at == Some(self.token.start)
            && let Some(existing) = self.error_here_mut()
        {
            if existing.message != message && !existing.notes.contains(&message) {
                existing.with_note(message.clone());
            }
            self.merged_error = SyntaxError::new(message, self.token.node.span());
            self.skip();
            if let Some(recover_set) = recover_set {
                self.recover_until(recover_set);
            }
            return &mut self.merged_error;
        }

        self.token.node.convert_to_error(message);

        let err_marker = self.marker();

        self.skip();

        if let Some(recover_set) = recover_set {
            self.recover_until(recover_set);
        }

        self.err_at(err_marker).expect("An error was just inserted")
    }

    /// Replaces the recovery set with `set` until the returned guard is dropped.
    ///
    /// Bind the guard as `let p = &mut p.recovering(set);`; deref coercion lets it stand in
    /// for the parser.
    #[must_use = "the scope ends when the guard is dropped; bind it with `let p = &mut ...`"]
    pub(crate) fn recovering(&mut self, set: SyntaxSet) -> impl DerefMut<Target = Self> {
        let outer = std::mem::replace(&mut self.recovery, set);
        compose_utils::defer(self, move |p| p.recovery = outer)
    }

    /// Returns the tokens that a rule enclosing the current one can use.
    pub(crate) fn recovery(&self) -> SyntaxSet {
        self.recovery
    }

    /// Returns whether a rule enclosing the current one can use the current token.
    pub(crate) fn at_recovery(&self) -> bool {
        self.at_recovery_in(self.recovery)
    }

    /// Returns whether a rule that can use `set` can use the current token.
    ///
    /// The keyword anchors in [`LINE_ANCHORS`](crate::set::LINE_ANCHORS) count only at the
    /// start of a line.
    pub(crate) fn at_recovery_in(&self, set: SyntaxSet) -> bool {
        self.at_set(set) && (!self.at_set(crate::set::LINE_ANCHORS) || self.had_leading_newline())
    }

    /// Consumes the current token, which no element of a repeating rule can start with.
    ///
    /// The token becomes an `expected …` error unless an error is already reported at
    /// this position, in which case it is consumed as it is. An opener is consumed with
    /// its whole group.
    pub(crate) fn skip_unexpected(&mut self, expected: &str) {
        if self.last_error_at == Some(self.token.start) {
            self.skip();
        } else {
            let kind = self.current();
            self.unexpected(eco_format!("expected {expected}, got {kind:?}"), None);
        }
    }

    /// Consumes the current token if it matches `kind`. Otherwise inserts an error.
    ///
    /// Returns `true` if the expected token was present; otherwise returns `false`.
    pub(crate) fn expect(&mut self, kind: SyntaxKind) -> bool {
        let at = self.at(kind);
        if at {
            self.eat();
        } else if kind == SyntaxKind::Ident && self.current().is_keyword() {
            self.current_expected(&format!("{kind:?}"));
        } else {
            self.expected(&format!("{kind:?}"));
        }
        at
    }

    /// Returns true if the current token is in the recovery set or if a newline
    /// can act as a soft boundary and is considered recoverable.
    fn can_recover_with(&self, recover_set: SyntaxSet) -> bool {
        recover_set.contains(self.current())
            || (recover_set.contains(SyntaxKind::LineBreak) && self.had_leading_newline())
    }

    /// Skips tokens until a token in the `recovery_set` is found or the end of input is
    /// reached.
    ///
    /// Groups are skipped whole, so no token inside a group the skip meets stops it.
    /// Used in combination with error reporting for safe continuation.
    pub(crate) fn recover_until(&mut self, recovery_set: SyntaxSet) {
        while !self.can_recover_with(recovery_set) && !self.end() {
            self.skip();
        }
    }

    /// Consumes the `>` that closes the angle brackets opened at `open_marker`, or reports
    /// them unclosed.
    ///
    /// Angle brackets open no delimiter group, because `<` is also a comparison, so their
    /// rules find the `>` themselves. When the node at `open_marker` is not `<`, the
    /// opener itself was missing and has already been reported, so no second error is
    /// added. An error already reported at the current position gains a note instead.
    pub(crate) fn expect_closing_angle(&mut self, open_marker: Marker) -> bool {
        if self.eat_if(SyntaxKind::Gt) {
            return true;
        }

        if self.nodes.get(open_marker.0).map(SyntaxNode::kind) != Some(SyntaxKind::Lt) {
            return false;
        }

        let opener = self[open_marker].span();
        self.report_unclosed(opener, SyntaxKind::Gt);
        false
    }

    /// Reports the group opened at `opener` as missing its `closer`, at the current
    /// position.
    ///
    /// An error already reported at the current position gains a note instead.
    fn report_unclosed(&mut self, opener: Span, closer: SyntaxKind) {
        if self.last_error_at == Some(self.token.start)
            && let Some(existing) = self.error_here_mut()
        {
            existing.with_note(eco_format!(
                "expected {} to close the group opened earlier",
                closer.descriptive_name()
            ));
            return;
        }

        err_unclosed_delim(self, opener, closer);
    }
}

// Delimiter groups
impl Parser<'_> {
    /// Consumes the current token, which must be `opener`, and enters its group.
    ///
    /// Until the returned group is closed, the token at the group's end reads as the end
    /// of input, so no rule inside the group can consume past it. The recovery set inside
    /// keeps only [`GROUP_KEEP`] of the set around, which closing the group restores.
    ///
    /// # Panics
    ///
    /// Panics if the current token is not `opener`.
    #[track_caller]
    pub(crate) fn open(&mut self, opener: SyntaxKind) -> Group {
        assert_eq!(self.current(), opener, "a group opens at its opener");
        self.enter_group()
    }

    /// Enters the group of `opener` if the current token is one.
    pub(crate) fn open_if(&mut self, opener: SyntaxKind) -> Option<Group> {
        self.at(opener).then(|| self.open(opener))
    }

    /// Enters the group of `opener`, or reports `opener` missing as
    /// [`expect`](Self::expect) does.
    pub(crate) fn expect_open(&mut self, opener: SyntaxKind) -> Option<Group> {
        if self.at(opener) {
            return Some(self.open(opener));
        }
        self.expect(opener);
        None
    }

    /// Leaves `group` at its end and consumes its closer.
    ///
    /// Tokens the rules inside left before the end are reported once and consumed. A
    /// group whose closer is missing is reported as unclosed. A closer of another kind
    /// written in its place is reported the same way and kept in the group. Returns
    /// whether the group's own closer was written.
    ///
    /// # Panics
    ///
    /// Panics if `group` is not the innermost open group.
    #[track_caller]
    pub(crate) fn close(&mut self, group: Group) -> bool {
        assert_eq!(
            group.depth,
            self.open_groups.len(),
            "a rule closes the innermost group, which it opened"
        );
        let closer = self.open_groups.last().expect("the group is open").closer;
        if !self.end() {
            let found = self.current();
            self.unexpected(
                eco_format!("expected {}, got {found:?}", closer.descriptive_name()),
                Some(syntax_set!(End)),
            );
        }

        let group = self.open_groups.pop().expect("the group is open");
        self.recovery = group.recovery;
        match group.end.closer {
            Closer::Matching => {
                self.bump();
                true
            }
            Closer::Mistyped => {
                // The error labels the mistyped closer, which the group keeps.
                self.report_unclosed(group.opener, group.closer);
                self.bump();
                false
            }
            Closer::Missing => {
                self.report_unclosed(group.opener, group.closer);
                false
            }
        }
    }

    /// Consumes the opener at the current token and enters its group.
    fn enter_group(&mut self) -> Group {
        let closer = closer_of(self.token.kind).expect("the current token opens a group");
        let group = OpenGroup {
            opener: self.token.node.span(),
            closer,
            end: self.groups.end_of(self.token.start),
            recovery: self.recovery,
        };
        self.recovery = self.recovery.intersect(GROUP_KEEP);
        self.bump();
        self.open_groups.push(group);
        Group {
            depth: self.open_groups.len(),
        }
    }

    /// Reports whether the current token is at the end of the innermost open group.
    fn at_group_end(&self) -> bool {
        self.is_past_group(self.token.start)
    }

    /// Reports whether a token starting at byte offset `start` lies at or after the end of
    /// the innermost open group.
    fn is_past_group(&self, start: usize) -> bool {
        self.open_groups
            .last()
            .is_some_and(|group| start >= group.end.at)
    }

    /// Consumes the current token, or the whole group when it is an opener.
    ///
    /// A skipped group is consumed with its closer, and nothing inside it is reported.
    ///
    /// # Panics
    ///
    /// Panics at the end of input or of the innermost open group.
    #[track_caller]
    pub(crate) fn skip(&mut self) {
        assert!(!self.end(), "no rule consumes the end of its input");
        let depth = self.open_groups.len();
        loop {
            if self.open_groups.len() > depth && self.at_group_end() {
                let group = self.open_groups.pop().expect("a skipped group is open");
                if group.end.closer != Closer::Missing {
                    self.bump();
                }
            } else if closer_of(self.token.kind).is_some() {
                let _ = self.enter_group();
            } else {
                self.bump();
            }
            if self.open_groups.len() == depth {
                return;
            }
        }
    }
}

impl<'s> Parser<'s> {
    pub(crate) fn new(text: &'s str, offset: usize, file_id: FileId) -> Self {
        let mut lexer = Lexer::new(text, file_id);
        lexer.jump(offset);
        let groups = Groups::new(text, lexer.clone());

        let mut nodes = vec![];
        let token = Self::lex(&mut lexer, &mut nodes);

        let mut parser = Self {
            text,
            lexer,
            token,
            nodes,
            nodes_created: 0,
            last_error_at: None,
            merged_error: SyntaxError::new("", Span::detached()),
            errors_reported: 0,
            recovery: syntax_set!(End),
            groups,
            open_groups: Vec::new(),
        };
        parser.count_nodes(parser.token.n_trivia + 1);
        parser
    }

    /// Returns a scanner over the tokens from the current one to the end of the innermost
    /// open group.
    pub fn scanner(&self) -> Scanner<'s> {
        let scanner = Scanner::new(self.lexer.clone()).with_offset(self.token.start);
        match self.open_groups.last() {
            Some(group) => scanner.with_limit(group.end.at),
            None => scanner,
        }
    }

    /// Wraps everything parsed into one root node of `kind`.
    fn finish_into(self, kind: SyntaxKind) -> SyntaxNode {
        assert!(self.end());
        assert!(
            self.open_groups.is_empty(),
            "every rule closes the groups it opens"
        );
        SyntaxNode::inner(kind, self.nodes)
    }

    /// Returns the kind of the current token, or [`SyntaxKind::End`] at the end of the
    /// innermost open group.
    #[inline]
    pub(crate) fn current(&self) -> SyntaxKind {
        if self.at_group_end() {
            SyntaxKind::End
        } else {
            self.token.kind
        }
    }

    pub(crate) fn last_text(&self) -> &'s str {
        let Some(last) = self.nodes.last() else {
            return "";
        };
        let Some(range) = last.span().range() else {
            return "";
        };

        self.get_text(range).unwrap_or_default()
    }

    pub(crate) fn last_node(&self) -> Option<&SyntaxNode> {
        self.nodes
            .iter()
            .rev()
            .find(|node| !node.kind().is_trivia())
    }

    pub(crate) fn get_text(&self, range: Range<usize>) -> Option<&'s str> {
        self.text.get(range)
    }

    pub(crate) fn current_text(&self) -> &'s str {
        match self.token.node.span().range() {
            Some(s) => self.text.get(s).expect("text should exist"),
            None => &self.text[self.token.start..self.current_end()],
        }
    }

    pub(crate) fn current_ident(&self) -> Option<&'s str> {
        (self.current() == SyntaxKind::Ident).then(|| self.current_text())
    }

    #[inline]
    pub(crate) fn current_node(&self) -> &SyntaxNode {
        &self.token.node
    }

    #[inline]
    pub(crate) fn current_span(&self) -> Span {
        self.current_node().span()
    }

    pub(crate) fn current_end(&self) -> usize {
        self.lexer.cursor()
    }

    /// Returns the kind of the token after the current one, or [`SyntaxKind::End`] when
    /// it lies at or after the end of the innermost open group.
    fn peek(&self) -> SyntaxKind {
        let mut lexer = self.lexer.clone();
        loop {
            let start = lexer.cursor();
            let (kind, _) = lexer.next();
            if self.is_past_group(start) {
                return SyntaxKind::End;
            }
            if !kind.is_trivia() {
                return kind;
            }
        }
    }

    pub(crate) fn peek_at(&self, kind: SyntaxKind) -> bool {
        self.peek() == kind
    }

    /// Returns whether the token after the current one is on the same line and not in
    /// `set`.
    ///
    /// The end of input, and the end of the innermost open group, count as on another
    /// line.
    pub(crate) fn followed_on_line_by_none_of(&self, set: SyntaxSet) -> bool {
        let mut lexer = self.lexer.clone();
        loop {
            let start = lexer.cursor();
            let (kind, _) = lexer.next();
            if lexer.newline() || kind == SyntaxKind::End || self.is_past_group(start) {
                return false;
            }
            if !kind.is_trivia() {
                return !set.contains(kind);
            }
        }
    }

    pub(crate) fn at(&self, kind: SyntaxKind) -> bool {
        self.current() == kind
    }

    pub(crate) fn at_set(&self, set: SyntaxSet) -> bool {
        set.contains(self.current())
    }

    pub(crate) fn end(&self) -> bool {
        self.at(SyntaxKind::End)
    }

    /// A marker that will point to the current token in the parser once it has been eaten.
    pub(crate) fn marker(&self) -> Marker {
        Marker(self.nodes.len())
    }

    /// A marker before doc comments leading the current token.
    /// Blank lines and ordinary comments do not break the association.
    pub(crate) fn before_doc_comments(&self) -> Marker {
        let trivia = self.token.trivia();
        let start_trivia = trivia.start;
        self.nodes[trivia]
            .iter()
            .position(|n| n.kind() == SyntaxKind::DocComment)
            .map_or(self.marker(), |index| Marker(start_trivia + index))
    }

    fn had_leading_newline(&self) -> bool {
        self.token.newline
    }

    /// Consumes the current token.
    ///
    /// # Panics
    ///
    /// Panics at the end of input or of the innermost open group, which no rule consumes,
    /// and at an opener, whose group a rule enters with [`open`](Self::open).
    #[track_caller]
    pub(crate) fn eat(&mut self) {
        assert!(!self.end(), "no rule consumes the end of its input");
        assert!(
            closer_of(self.token.kind).is_none(),
            "a rule enters a group through `open`"
        );
        self.bump();
    }

    /// Consumes the current token, whatever it is.
    fn bump(&mut self) {
        self.nodes.push(std::mem::take(&mut self.token.node));
        self.token = Self::lex(&mut self.lexer, &mut self.nodes);
        self.count_nodes(self.token.n_trivia + 1);
    }

    pub(crate) fn eat_if(&mut self, kind: SyntaxKind) -> bool {
        let at = self.at(kind);
        if at {
            self.eat();
        }
        at
    }

    /// Eat the current token and wrap the eaten tokens from `from` onwards with kind
    pub(crate) fn eat_and_wrap(&mut self, from: Marker, kind: SyntaxKind) {
        self.eat();
        self.wrap(from, kind);
    }

    /// Wraps the nodes from `from` onwards in an inner node of `kind`.
    ///
    /// The current token's leading trivia stays outside the new node so it can lead the
    /// next item, which keeps doc comments attachable to that item. Errors reported at the
    /// current position follow that trivia and are wrapped; the trivia moves after the
    /// new node.
    pub(crate) fn wrap(&mut self, from: impl Into<Marker>, kind: SyntaxKind) {
        let from = from.into();
        let trivia = self.token.trivia();

        if from.0 > trivia.start {
            // Only nodes reported after the trivia belong to this node.
            let children = self.nodes.split_off(from.0.max(trivia.end));
            self.nodes.push(SyntaxNode::inner(kind, children));
        } else {
            let reported = self.nodes.split_off(trivia.end);
            let leading = self.nodes.split_off(trivia.start);
            let mut children = self.nodes.split_off(from.0);
            children.extend(reported);
            self.nodes.push(SyntaxNode::inner(kind, children));
            self.token.trivia_start = self.nodes.len();
            self.nodes.extend(leading);
        }
        self.count_nodes(1);
    }

    /// Records newly created nodes and, in debug builds, enforces the node budget.
    fn count_nodes(&mut self, count: usize) {
        self.nodes_created += count;
        debug_assert!(
            self.nodes_created <= self.node_budget(),
            "parser created {} nodes for {} bytes; a rule repeats without consuming input",
            self.nodes_created,
            self.text.len(),
        );
    }

    /// Returns the most nodes that parsing this parser's input may create.
    ///
    /// The budget grows linearly with the input, so it only fails when node creation
    /// is unbounded relative to the source.
    fn node_budget(&self) -> usize {
        NODE_BUDGET_PER_BYTE * self.text.len() + NODE_BUDGET_BASE
    }

    fn lex(lexer: &mut Lexer, nodes: &mut Vec<SyntaxNode>) -> Token {
        let trivia_start = nodes.len();
        let mut start = lexer.cursor();
        let (mut kind, mut node) = lexer.next();
        let mut had_newline = false;
        let mut n_trivia = 0;

        while kind.is_trivia() || kind == SyntaxKind::Error {
            had_newline |= lexer.newline();
            n_trivia += 1;
            nodes.push(node);
            start = lexer.cursor();
            (kind, node) = lexer.next();
        }

        Token {
            kind,
            node,
            newline: had_newline,
            start,
            trivia_start,
            n_trivia,
        }
    }
}

/// Nodes the parser may create per byte of input before the node budget fails.
const NODE_BUDGET_PER_BYTE: usize = 16;

/// Nodes the parser may create regardless of input length.
const NODE_BUDGET_BASE: usize = 256;

// Represents a node's position in the parser.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub(crate) struct Marker(pub(crate) usize);

#[derive(Debug, Clone)]
pub(crate) struct Token {
    pub(crate) kind: SyntaxKind,
    pub(crate) node: SyntaxNode,
    // Whether the preceding token had a trailing newline
    pub(crate) newline: bool,

    pub(crate) start: usize,

    /// Index in [`Parser::nodes`] of the first trivia node leading this token.
    trivia_start: usize,

    /// Number of trivia nodes leading this token, including lexer error tokens.
    n_trivia: usize,
}

impl Token {
    /// Returns the indices in [`Parser::nodes`] of the trivia leading this token.
    fn trivia(&self) -> Range<usize> {
        self.trivia_start..self.trivia_start + self.n_trivia
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_utils::test_file_id;

    fn kinds(nodes: &[SyntaxNode]) -> Vec<SyntaxKind> {
        nodes.iter().map(SyntaxNode::kind).collect()
    }

    /// An error's message, labels, and source text.
    type Reported<'a> = (String, Vec<String>, &'a str);

    /// Parses `code` as a module and returns its top-level items and its errors.
    fn module(code: &str) -> (Vec<SyntaxKind>, Vec<Reported<'_>>) {
        let tree = crate::test_utils::test_parse_module(code);
        let items = tree
            .children()
            .map(SyntaxNode::kind)
            .filter(|kind| !kind.is_trivia())
            .collect();
        let errors = tree
            .errors()
            .into_iter()
            .map(|error| {
                let range = error.span.range().expect("a parse error has a source span");
                let labels = error
                    .labels
                    .iter()
                    .map(|label| label.message.to_string())
                    .chain(error.label_message.as_ref().map(ToString::to_string))
                    .collect();
                (error.message.to_string(), labels, &code[range])
            })
            .collect();
        (items, errors)
    }

    #[test]
    fn a_broken_group_stays_inside_its_item() {
        let inputs = [
            "fn f() {\n    if (x) {\n        a();\n}\nfn g() {}",
            "fn f() { if x } fn g() { 1 }",
            "fn f() {\n    foo({ let a = 1 + ), 2);\n}\nfn g() {}",
            "fn f() {\n    if (a) { b ]\n}\nfn g() {}",
            "fn f() {\n    { |a, b) c }\n}\nfn g() {}",
            "fn f() {\n    a();\n\nfn g() {}",
            "fn f() {\n    use root::{a,\n    let b = 4;\n}\nfn g() {}",
        ];
        for input in inputs {
            let (items, errors) = module(input);
            assert_eq!(items, [SyntaxKind::FnItem, SyntaxKind::FnItem], "{input}");
            assert!(!errors.is_empty(), "{input}");
        }
    }

    #[test]
    fn balanced_delimiters_parse_whatever_their_indentation() {
        let (items, errors) = module("fn f() {\nif (x) {\na();\n        }\n}\nfn g() {}");
        assert_eq!(items, [SyntaxKind::FnItem, SyntaxKind::FnItem]);
        assert_eq!(errors, []);
    }

    #[test]
    fn a_missing_closer_is_reported_on_the_group_the_indentation_shows() {
        let code = "fn f() {\n    if (x) {\n        a();\n}\nfn g() {}";
        let errors = crate::test_utils::test_parse_module(code).errors();
        let [error] = errors.as_slice() else {
            panic!("one error: {errors:?}");
        };
        assert_eq!(error.message, "unclosed delimiter");
        let if_body = code
            .find("{\n        a")
            .expect("the code has an `if` body");
        assert_eq!(error.span.range(), Some(if_body..if_body + 1));
    }

    #[test]
    fn a_mistyped_closer_ends_its_group_with_one_error() {
        let (items, errors) = module("fn f() {\n    if (a) { b ]\n}\nfn g() {}");
        assert_eq!(items, [SyntaxKind::FnItem, SyntaxKind::FnItem]);
        let [(message, labels, _)] = errors.as_slice() else {
            panic!("one error: {errors:?}");
        };
        assert_eq!(message, "unclosed delimiter");
        assert!(
            labels
                .iter()
                .any(|label| label == "unexpected closing delimiter `]`"),
            "{labels:?}"
        );
    }

    #[test]
    fn a_closer_meant_for_the_group_around_still_ends_the_inner_one() {
        let (items, errors) = module("fn f() {\n    foo({ let a = 1 ), 2);\n}\nfn g() {}");
        assert_eq!(items, [SyntaxKind::FnItem, SyntaxKind::FnItem]);
        let [(message, labels, _)] = errors.as_slice() else {
            panic!("one error: {errors:?}");
        };
        assert_eq!(message, "unclosed delimiter");
        assert!(
            labels
                .iter()
                .any(|label| label == "unexpected closing delimiter `)`"),
            "{labels:?}"
        );
    }

    #[test]
    fn a_stray_closer_inside_a_group_is_skipped_by_its_list() {
        let code = "f(1, ], 2);\nlet y = 2;";
        let tree = crate::test_utils::test_parse(code);
        let [error] = tree.errors().try_into().expect("one error");
        let range = error.span.range().expect("a parse error has a source span");
        assert_eq!(&code[range], "]");
        fn find(node: &SyntaxNode, kind: SyntaxKind) -> Option<&SyntaxNode> {
            if node.kind() == kind {
                return Some(node);
            }
            node.children().find_map(|child| find(child, kind))
        }
        let args = find(&tree, SyntaxKind::Args).expect("the call has arguments");
        let ints = args
            .children()
            .filter(|node| node.kind() == SyntaxKind::Int)
            .count();
        assert_eq!(ints, 2);
    }

    #[test]
    fn a_skip_never_leaves_its_group() {
        // `if` without `(` skips to the next `{`, which lies in the next item.
        let (items, errors) = module("fn f() { if x } fn g() { 1 }");
        assert_eq!(items, [SyntaxKind::FnItem, SyntaxKind::FnItem]);
        assert!(
            errors.iter().all(|(_, _, text)| !text.contains('g')),
            "{errors:?}"
        );
    }

    #[test]
    fn an_unclosed_parenthesis_ends_before_a_semicolon() {
        let tree = crate::test_utils::test_parse("foo(1, 2;\nlet y = 2;");
        assert_eq!(tree.errors().len(), 1);
        assert!(
            tree.children()
                .any(|node| node.kind() == SyntaxKind::LetBinding)
        );
    }

    #[test]
    #[should_panic(expected = "a rule enters a group through `open`")]
    fn eating_an_opener_is_rejected() {
        let mut p = Parser::new("(a)", 0, test_file_id());
        p.eat();
    }

    #[test]
    #[should_panic(expected = "a rule closes the innermost group, which it opened")]
    fn closing_an_outer_group_first_is_rejected() {
        let mut p = Parser::new("([a])", 0, test_file_id());
        let outer = p.open(SyntaxKind::LeftParen);
        let _inner = p.open(SyntaxKind::LeftBracket);
        p.close(outer);
    }

    #[test]
    fn a_group_reads_its_end_as_the_end_of_input() {
        let mut p = Parser::new("(a) b", 0, test_file_id());
        let group = p.open(SyntaxKind::LeftParen);
        assert_eq!(p.peek(), SyntaxKind::End);
        p.eat();
        assert!(p.end());
        assert!(p.scanner().next().unwrap().is_none());
        assert!(p.close(group));
        assert_eq!(p.current(), SyntaxKind::Ident);
    }

    #[test]
    fn every_list_terminates_on_a_token_that_starts_no_element() {
        let inputs = [
            "class A { ? }",
            "A { ? }",
            "[?]",
            "fn f(?) {}",
            "f(?)",
            "{ ? => a }",
            "impl A { ? }",
            "interface I { ? }",
            "use a::{?};",
            "match (x) { ? }",
            "let { ? } = a;",
            "let x: fn(?) -> A = a;",
            "let x: A<?> = a;",
            "fn f<?>() {}",
            "fn f() where ? {}",
        ];
        for input in inputs {
            crate::test_utils::assert_recovers(input);
        }
    }

    #[test]
    fn errors_at_one_position_merge_into_the_first() {
        let mut p = Parser::new("a", 0, test_file_id());
        p.insert_error_here("first");
        p.insert_error_here("second")
            .with_hint("dropped with the merged error");

        let errors = p
            .nodes
            .iter()
            .flat_map(SyntaxNode::errors)
            .collect::<Vec<_>>();
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].message, "first");
        assert_eq!(errors[0].notes.as_slice(), ["second"]);
        assert!(errors[0].hints.is_empty());
    }

    #[test]
    fn errors_at_later_positions_are_separate() {
        let mut p = Parser::new("a b", 0, test_file_id());
        p.insert_error_here("at a");
        p.eat();
        p.insert_error_here("at b");

        let errors = p
            .nodes
            .iter()
            .flat_map(SyntaxNode::errors)
            .collect::<Vec<_>>();
        assert_eq!(errors.len(), 2);
    }

    #[test]
    fn an_error_here_carries_no_source_text() {
        let mut p = Parser::new("a", 0, test_file_id());
        p.insert_error_here("expected something else");

        assert_eq!(kinds(&p.nodes), [SyntaxKind::Error]);
        assert_eq!(p.nodes[0].text(), "");
        assert_eq!(p.current_text(), "a");
    }

    #[test]
    fn wrap_keeps_a_reported_error_inside_and_trivia_outside() {
        let mut p = Parser::new("a b", 0, test_file_id());
        let m = p.marker();
        p.eat();
        p.insert_error_here("expected a comma");
        p.wrap(m, SyntaxKind::Code);

        assert_eq!(kinds(&p.nodes), [SyntaxKind::Code, SyntaxKind::WhiteSpace]);
        assert_eq!(
            kinds(&p.nodes[0].to_children()),
            [SyntaxKind::Ident, SyntaxKind::Error]
        );
    }

    #[test]
    fn an_error_merges_after_a_wrap_moved_it() {
        let mut p = Parser::new("a b", 0, test_file_id());
        let m = p.marker();
        p.eat();
        p.insert_error_here("first");
        p.wrap(m, SyntaxKind::Code);
        p.insert_error_here("second");

        let errors = p
            .nodes
            .iter()
            .flat_map(SyntaxNode::errors)
            .collect::<Vec<_>>();
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].notes.as_slice(), ["second"]);
    }
}
