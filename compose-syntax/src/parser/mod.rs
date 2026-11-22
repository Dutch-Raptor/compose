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
mod pattern;
mod statements;
mod ty;

use crate::file::FileId;
use crate::kind::SyntaxKind;
use crate::node::SyntaxNode;
use crate::parser::items::module_contents;
use crate::scanner::Scanner;
use crate::set::{SyntaxSet, syntax_set};
use crate::{Lexer, Span, SyntaxError};
use compose_utils::trace_log;
use ecow::{EcoString, eco_format};
use expressions::err_unclosed_delim;
use std::ops::{Index, IndexMut, Range};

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

impl IndexMut<Marker> for Parser<'_> {
    fn index_mut(&mut self, index: Marker) -> &mut Self::Output {
        &mut self.nodes[index.0]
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

    /// Inserts a syntax error node before the current token position.
    ///
    /// The span will be 0 sized.
    pub(crate) fn insert_error_before(
        &mut self,
        message: impl Into<EcoString>,
    ) -> &mut SyntaxError {
        let (span, text) = match self.last_node() {
            Some(v) => (v.span().after(), ""),
            None => (self.token.node.span(), ""),
        };
        let error = SyntaxNode::error(SyntaxError::new(message.into(), span), text);

        trace_log!("inserting error: {:?}", error);
        self.push_node(error);

        self.last_err().unwrap()
    }

    /// Inserts a syntax error node at the current token position.
    ///
    /// The error message is stored and will be included in the final CST as a [SyntaxNode::Error].
    /// Returns a mutable reference to the inserted error for immediate editing or tagging.
    pub(crate) fn insert_error_here(&mut self, message: impl Into<EcoString>) -> &mut SyntaxError {
        let error = SyntaxNode::error(
            SyntaxError::new(message.into(), self.token.node.span()),
            self.token.node.text(),
        );
        trace_log!("inserting error: {:?}", error);
        self.push_node(error);

        self.last_err().unwrap()
    }

    pub(crate) fn insert_error_at(
        &mut self,
        span: Span,
        message: impl Into<EcoString>,
    ) -> &mut SyntaxError {
        let text = span
            .range()
            .and_then(|r| self.get_text(r))
            .unwrap_or_default();

        let error = SyntaxNode::error(SyntaxError::new(message.into(), span), text);
        trace_log!(
            "inserting error: {:?}, text: {:?}, span: {:?}",
            error,
            text,
            span
        );
        self.push_node(error);

        self.last_err().unwrap()
    }

    /// Returns a mutable reference to the error at the given `Marker` if it exists.
    pub(crate) fn err_at(&mut self, at: Marker) -> Option<&mut SyntaxError> {
        self.nodes.get_mut(at.0).and_then(|n| n.error_mut())
    }

    /// Returns the most recently inserted syntax error node in the parser.
    pub fn last_err(&mut self) -> Option<&mut SyntaxError> {
        self.nodes.iter_mut().rev().find_map(|n| n.error_mut())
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
        let message = message.into();
        trace_log!("error_unexpected: {}", message);
        self.token.node.convert_to_error(match message.as_str() {
            "" => eco_format!("unexpected token {:?}", self.token.kind),
            _ => message,
        });

        let err_marker = self.marker();

        self.eat();

        if let Some(recover_set) = recover_set {
            self.recover_until(recover_set);
        }

        self.err_at(err_marker).expect("An error was just inserted")
    }

    /// Consumes the current token if it matches `kind`. Otherwise inserts an error.
    ///
    /// Returns `true` if the expected token was present; otherwise returns `false`.
    pub(crate) fn expect(&mut self, kind: SyntaxKind) -> bool {
        let at = self.at(kind);
        if at {
            self.eat();
        } else if kind == SyntaxKind::Ident && self.token.kind.is_keyword() {
            self.token.node.expected(eco_format!("{kind:?}"));
        } else {
            self.balanced &= !kind.is_grouping();
            self.expected(&format!("{kind:?}"));
        }
        at
    }

    /// Like `expect`, but attempts to recover by consuming the current token if it matches
    /// a recovery set. Returns `true` if the expected token or a recovery token was consumed.
    pub(crate) fn expect_or_recover(
        &mut self,
        expected: SyntaxKind,
        recover_set: SyntaxSet,
    ) -> bool {
        if self.at(expected) {
            self.eat();
            return true;
        }

        self.expected(&format!("{expected:?}"));
        if self.can_recover_with(recover_set) {
            self.eat()
        }
        false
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
        };
        parser.count_nodes(parser.token.n_trivia + 1);
        parser
    }

    pub fn scanner(&self) -> Scanner<'s> {
        Scanner::new(self.lexer.clone()).with_offset(self.token.start)
    }

    pub(crate) fn finish(self) -> Vec<SyntaxNode> {
        self.nodes
    }

    fn finish_into(self, kind: SyntaxKind) -> SyntaxNode {
        assert!(self.end());
        SyntaxNode::inner(kind, self.finish())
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

    fn before_trivia(&self) -> Marker {
        Marker(self.nodes.len().saturating_sub(self.token.n_trivia))
    }

    /// A marker before doc comments leading the current token.
    /// Blank lines and ordinary comments do not break the association.
    pub(crate) fn before_doc_comments(&self) -> Marker {
        let start_trivia = self.nodes.len().saturating_sub(self.token.n_trivia);
        self.nodes[start_trivia..]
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

    /// Wrap the eaten tokens from `from` onwards with kind
    pub(crate) fn wrap(&mut self, from: Marker, kind: SyntaxKind) {
        // The lexer has already placed trivia leading the current token in
        // `nodes`. Keep it outside this node so it can lead the next syntax
        // item (and so doc comments remain attachable to that item).
        let to = self.before_trivia().0;
        let from = from.0.min(to);

        let children = self.nodes.drain(from..to).collect();
        self.nodes.insert(from, SyntaxNode::inner(kind, children));
        self.count_nodes(1);
    }

    /// Appends a node created by the parser rather than lexed from the source.
    fn push_node(&mut self, node: SyntaxNode) {
        self.nodes.push(node);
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

    n_trivia: usize,
}
