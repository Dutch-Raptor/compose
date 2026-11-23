//! Recovery-capable recursive-descent parsing and concrete-tree construction.
//!
//! Grammar modules operate on [`Parser`], while this module owns token movement,
//! markers, delimiter recovery, and the public whole-module/body entry points.

mod classes;
mod control_flow;
mod expressions;
mod extensions;
mod funcs;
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
use crate::parser::items::module_contents;
use crate::scanner::Scanner;
use crate::set::{SyntaxSet, syntax_set};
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
    statements::code(&mut p, syntax_set!(End));
    p.finish_into(SyntaxKind::Code)
}

/// Parse a module with absolute source offsets for its lexer spans.
pub fn parse_with_offset(text: &str, file_id: FileId, offset: usize) -> SyntaxNode {
    let mut p = Parser::new(text, offset, file_id);

    module_contents(&mut p, syntax_set!(End));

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
///
/// # Fields
///
/// - `text`: The original source text being parsed.
/// - `lexer`: The tokenizer that produces a stream of tokens from the input text.
/// - `token`: The current token the parser is examining.
/// - `balanced`: Internal state used for delimiter tracking (e.g., braces, parentheses).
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

    /// Tracks whether the parser is currently inside a balanced region (e.g., matching braces).
    balanced: bool,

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

    /// Emits a custom error message for an unexpected token and optionally recovers.
    ///
    /// If `recover_set` is provided, the parser will skip tokens until it finds a token
    /// in the recovery set or reaches EOF. Returns the inserted [SyntaxError].
    pub(crate) fn unexpected(
        &mut self,
        message: impl Into<EcoString>,
        recover_set: Option<SyntaxSet>,
    ) -> &mut SyntaxError {
        self.balanced &= !self.token.kind.is_grouping();
        let message = match message.into() {
            message if message.is_empty() => eco_format!("unexpected token {:?}", self.token.kind),
            message => message,
        };
        trace_log!("error_unexpected: {}", message);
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
            self.eat();
            if let Some(recover_set) = recover_set {
                self.recover_until(recover_set);
            }
            return &mut self.merged_error;
        }

        self.token.node.convert_to_error(message);

        let err_marker = self.marker();

        self.eat();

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

    /// Scopes the recovery set to a delimited group that ends at `closer`.
    ///
    /// The group keeps the anchors and closers of the rules around it and drops their
    /// separators, which cannot be reached from inside the group.
    #[must_use = "the scope ends when the guard is dropped; bind it with `let p = &mut ...`"]
    pub(crate) fn in_group(&mut self, closer: SyntaxKind) -> impl DerefMut<Target = Self> {
        let set = self.recovery.intersect(crate::set::GROUP_KEEP).add(closer);
        self.recovering(set)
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

    /// Reports the current opening delimiter as unexpected and consumes its whole group.
    ///
    /// Without a matching closer only the opener is consumed.
    pub(crate) fn unexpected_group(&mut self, message: impl Into<EcoString>) {
        let closer = {
            let mut scanner = self.scanner();
            match scanner.next() {
                Ok(Some(_)) => scanner.matching_closing_delim().ok().flatten(),
                _ => None,
            }
        };
        self.unexpected(message, None);
        if let Some(closer) = closer {
            self.recover_until_node(&closer);
            self.eat_if(closer.kind());
        }
    }

    /// Consumes the current token, which no element of a repeating rule can start with.
    ///
    /// The token becomes an `expected …` error unless an error is already reported at
    /// this position, in which case it is consumed as it is.
    pub(crate) fn skip_unexpected(&mut self, expected: &str) {
        if self.last_error_at == Some(self.token.start) {
            self.eat();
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
        } else if kind == SyntaxKind::Ident && self.token.kind.is_keyword() {
            self.current_expected(&format!("{kind:?}"));
        } else {
            self.balanced &= !kind.is_grouping();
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

    /// Skips tokens until a token in the `recovery_set` is found or EOF is reached.
    ///
    /// Used in combination with error reporting for safe continuation.
    ///
    /// ### Behaviour
    ///
    /// Stops advancing when the current token is in the recovery set or at EOF.
    pub(crate) fn recover_until(&mut self, recovery_set: SyntaxSet) {
        while !self.can_recover_with(recovery_set) && !self.end() {
            self.eat();
        }
    }

    /// skips tokens until the given node, based on its span
    pub(crate) fn recover_until_node(&mut self, node: &SyntaxNode) {
        while !self.end() {
            if self.token.node.span() == node.span() {
                break;
            }
            self.eat();
        }
    }

    /// Tries to consume a closing delimiter like `}` or `)` or reports a matching open delimiter as unclosed.
    ///
    /// This is used for detecting unbalanced groupings.
    /// If the current token is a closing delimiter, it is consumed; otherwise, an error is inserted
    /// pointing to the `open_marker` as the source of the unclosed delimiter.
    ///
    /// When the node at `open_marker` is not the opening delimiter, the opener itself was
    /// missing and has already been reported, so no second error is added. An error already
    /// reported at the current position gains a note instead.
    #[track_caller]
    pub(crate) fn expect_closing_delimiter(
        &mut self,
        open_marker: Marker,
        expected_closing: SyntaxKind,
    ) -> bool {
        debug_assert!(expected_closing.is_grouping());
        if self.eat_if(expected_closing) {
            return true;
        }

        let opener = self.nodes.get(open_marker.0).map(SyntaxNode::kind);
        if opener != expected_closing.matching_delimiter() {
            return false;
        }

        if self.last_error_at == Some(self.token.start)
            && let Some(existing) = self.error_here_mut()
        {
            existing.with_note(eco_format!(
                "expected `{}` to close the group opened earlier",
                expected_closing.descriptive_name()
            ));
            return false;
        }

        err_unclosed_delim(self, open_marker, expected_closing);

        false
    }
}

impl<'s> Parser<'s> {
    pub(crate) fn new(text: &'s str, offset: usize, file_id: FileId) -> Self {
        let mut lexer = Lexer::new(text, file_id);
        lexer.jump(offset);

        let mut nodes = vec![];
        let token = Self::lex(&mut lexer, &mut nodes);

        let mut parser = Self {
            text,
            lexer,
            token,
            balanced: true,
            nodes,
            nodes_created: 0,
            last_error_at: None,
            merged_error: SyntaxError::new("", Span::detached()),
            errors_reported: 0,
            recovery: syntax_set!(End),
        };
        parser.count_nodes(parser.token.n_trivia + 1);
        parser
    }

    pub fn scanner(&self) -> Scanner<'s> {
        Scanner::new(self.lexer.clone()).with_offset(self.token.start)
    }

    /// Wraps everything parsed into one root node of `kind`.
    fn finish_into(self, kind: SyntaxKind) -> SyntaxNode {
        assert!(self.end());
        SyntaxNode::inner(kind, self.nodes)
    }

    #[inline]
    pub(crate) fn current(&self) -> SyntaxKind {
        self.token.kind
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
        (self.token.kind == SyntaxKind::Ident).then(|| self.current_text())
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

    // Peeks the token kind after current
    fn peek(&self) -> SyntaxKind {
        let mut lexer = self.lexer.clone();
        loop {
            let (kind, _) = lexer.next();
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
    /// The end of input counts as on another line.
    pub(crate) fn followed_on_line_by_none_of(&self, set: SyntaxSet) -> bool {
        let mut lexer = self.lexer.clone();
        loop {
            let (kind, _) = lexer.next();
            if lexer.newline() || kind == SyntaxKind::End {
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

    pub(crate) fn eat(&mut self) {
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
