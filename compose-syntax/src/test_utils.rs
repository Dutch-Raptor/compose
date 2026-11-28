//! Parsing assertions and tree renderers for syntax tests.
//!
//! Use [`assert_parse_tree`] for snapshot-style grammar tests and
//! [`assert_tokens`] when token boundaries or trivia are the behavior under test.

use crate::file::FileId;
use crate::kind::SyntaxKind;
use crate::{Lexer, Span, SyntaxError, SyntaxNode};
use compose_error_codes::ErrorCode;
use extension_traits::extension;
use std::num::NonZeroU16;
use std::ops::Range;

/// Creates a non-interned file id for testing.
pub const fn test_file_id() -> FileId {
    FileId::from_raw(NonZeroU16::new(1).unwrap())
}

/// Cursor over parsed top-level nodes used by [`assert_ast!`].
pub struct AstTester {
    /// Parsed nodes traversed by the assertion macro.
    pub nodes: Vec<SyntaxNode>,
    /// Position of the next node to inspect.
    pub pos: usize,
}

impl AstTester {
    /// Parses `code` as a body and starts before its first node.
    #[track_caller]
    pub fn new(code: &str) -> Self {
        let p = assert_parse(code);
        Self {
            nodes: p.nodes,
            pos: 0,
        }
    }

    /// Advances past trivia without consuming the next significant node.
    pub fn skip_whitespace(&mut self) {
        while let Some(node) = self.nodes.get(self.pos)
            && node.kind().is_trivia()
        {
            self.pos += 1;
        }
    }

    /// Consumes one node and advances to the next significant node.
    pub fn advance(&mut self) {
        self.pos += 1;
        self.skip_whitespace();
    }
}

#[macro_export]
/// Asserts typed AST projections over a parsed source body.
macro_rules! assert_ast {
    // Entry point: Parse then pass along to inner calls
    ($code:expr, $($tt:tt)*) => {{
        let mut p = $crate::test_utils::AstTester::new($code);
        p.skip_whitespace();
        $crate::test_utils::assert_ast!(@top p, $($tt)*);
    }};

    // Top level binding: Type as var { ... }
    (@top $tester:ident, $var:ident as $ty:ty { $($inner:tt)* } $($rest:tt)*) => {
        #[allow(
            unused,
            reason = "some macro invocations need AstNode for casting while others bind an already concrete node"
        )]
        use $crate::ast::AstNode;
        $tester.skip_whitespace();
        let idx = $tester.pos;
        $tester.advance();
        let node = &$tester.nodes[idx];
        let $var = node
            .cast::<$ty>()
            .expect(&format!("failed to cast to {} at {idx}, got: {:?}", stringify!($ty), node.kind()));

        $crate::assert_ast!(@seq &idx.to_string(), $($inner)*);

        $crate::assert_ast!(@top $tester, $($rest)*);
    };

    // discard the rest of the top level nodes
    (@top $tester:ident, ...) => {
        $tester.pos = $tester.nodes.len();
    };

    // End of top level
    (@top $tester:ident, ) => {
        assert_eq!($tester.pos, $tester.nodes.len(), "Not all nodes were consumed: {:#?}", &$tester.nodes[$tester.pos..]);
    };

    // Sequence: iterable expression => [ ... ]
    (@seq $path:expr, $expr:expr => [ $($inner:tt)* ] $($rest:tt)*) => {
        let mut iter = $expr.enumerate();
        $crate::assert_ast!(@loop $path, iter, $($inner)*);
        $crate::assert_ast!(@seq $path, $($rest)*);
    };

    // Sequence: with new casted variable binding: with var: Type => { ... }
    (@seq $path:expr, with $inner_var:ident: $ty:ty = $expr:expr => { $($inner:tt)* } $($rest:tt)*) => {
        {
        let $inner_var = $expr;
        let $inner_var = $inner_var.cast::<$ty>().expect(&format!("failed to cast to {} at {}", stringify!($ty), $path));
        let _sub_path = format!("{}.{}", $path, stringify!($inner_var));
        $crate::assert_ast!(@seq &_sub_path, $($inner)*);
        }
        $crate::assert_ast!(@seq $path, $($rest)*);
    };

    // Expression within a node
    (@seq $path:expr, $expr:expr; $($rest:tt)*) => {{
        $expr;
        $crate::assert_ast!(@seq $path, $($rest)*);
    }};

    // Statement within a node
    (@seq $path:expr, $stmt:stmt; $($rest:tt)*) => {{
        $stmt
        $crate::assert_ast!(@seq $path, $($rest)*);
    }};

    // End of sequence
    (@seq $path:expr,) => {};

    // Loop element (within an iterable expression): Type as var { ... }
    (@loop $path:expr, $iter:ident, $var:ident as $ty:ty { $($inner:tt)* } $($rest:tt)*) => {
        {
            let _item = $iter.next().expect("failed to get next value");
            let idx = _item.0;
            let _sub_path = format!("{}.{}", $path, idx);
            let $var = _item.1.cast::<$ty>().expect(&format!("failed to cast to {}", stringify!($ty)));
            $crate::assert_ast!(@seq &_sub_path, $($inner)*);
        }

        $crate::assert_ast!(@loop $path, $iter, $($rest)*);
    };

    // discard rest of the items
    (@loop $path:expr, $iter:ident, ...) => {
        // drain the iter
        while let Some(_) = $iter.next() { }
    };

    // end loop
    (@loop $path:expr, $iter:ident,) => {
        assert_eq!($iter.next().is_none(), true, "Not all values were consumed at {}", $path);
    };


    // --------------
    // error handlers
    // --------------

    (@seq $path:expr, with $(rest:tt)*) => {
        compile_error!("with usage: with <var_name>: <type> = <expr> => { ... }")
    };

    (@loop, $path:expr, $iter:ident, $(rest:tt)*) => {
        compile_error!("loop usage: <type> as <var> { ... }")
    };
}

pub use assert_ast;

/// Parses `code` as a function body for syntax tests.
pub fn test_parse(code: &str) -> SyntaxNode {
    let file_id = FileId::new("main.comp");
    crate::parse_body(code, file_id)
}

/// Parses module source explicitly, including its module-scope restrictions.
pub fn test_parse_module(code: &str) -> SyntaxNode {
    crate::parse(code, test_file_id())
}

/// Parses a body, rejects diagnostics, and returns a cursor over its children.
#[track_caller]
pub fn assert_parse(code: &str) -> NodesTester {
    let node = test_parse(code);

    let errors = node.errors();

    assert_eq!(errors, vec![]);

    NodesTester::new(node.to_children())
}

/// Parses a body and verifies its warning codes in source order.
pub fn assert_parse_with_warnings(code: &str, expected_warnings: &[ErrorCode]) -> NodesTester {
    let nodes = test_parse(code).to_children();
    let actual = nodes
        .iter()
        .flat_map(|node| node.warnings())
        .map(|warning| warning.code)
        .collect::<Vec<_>>();

    assert_eq!(actual.len(), expected_warnings.len());

    for (actual, expected) in actual.iter().zip(expected_warnings.iter()) {
        assert_eq!(actual, &Some(expected));
    }

    let errors = nodes
        .iter()
        .flat_map(|node| node.errors())
        .map(|error| error.code)
        .collect::<Vec<_>>();

    assert_eq!(errors, vec![]);

    NodesTester::new(nodes)
}

/// Parses a body and verifies its error codes in source order.
pub fn assert_parse_with_errors(code: &str, expected_errors: &[ErrorCode]) -> NodesTester {
    let nodes = test_parse(code).to_children();
    let actual = nodes
        .iter()
        .flat_map(|node| node.errors())
        .map(|error| error.code)
        .collect::<Vec<_>>();

    assert_eq!(actual.len(), expected_errors.len());

    for (actual, expected) in actual.iter().zip(expected_errors.iter()) {
        assert_eq!(actual, &Some(expected));
    }

    NodesTester::new(nodes)
}

/// Parses malformed body source and returns its errors in source order.
///
/// Recovery must terminate and report at least one error. Errors that consume nothing
/// merge per position and every other error consumes a token, so at most one error may
/// be reported per significant token, plus one at the end of input.
#[track_caller]
pub fn assert_recovers(code: &str) -> Vec<SyntaxError> {
    let errors = test_parse(code).errors();
    assert!(!errors.is_empty(), "expected `{code}` to report an error");

    let mut lexer = Lexer::new(code, test_file_id());
    let mut tokens = 0;
    loop {
        match lexer.next().0 {
            SyntaxKind::End => break,
            kind if kind.is_trivia() => {}
            _ => tokens += 1,
        }
    }
    assert!(
        errors.len() <= tokens + 1,
        "`{code}` reported {} errors for {tokens} tokens: {errors:#?}",
        errors.len(),
    );

    errors
}

/// Cursor for declarative assertions over one sequence of sibling nodes.
pub struct NodesTester {
    path: Vec<SyntaxKind>,
    /// Sibling nodes traversed by the assertion macros.
    pub nodes: Vec<SyntaxNode>,
    pos: usize,
    /// When set, trivia is never skipped implicitly and must be asserted explicitly.
    strict: bool,
}

impl NodesTester {
    /// Starts a lenient cursor at the first node in `nodes`; trivia is skipped unless asserted.
    pub fn new(nodes: Vec<SyntaxNode>) -> Self {
        Self {
            nodes,
            pos: 0,
            path: vec![],
            strict: false,
        }
    }

    /// Requires every trivia node to be asserted explicitly, in this cursor and its children.
    pub fn strict(mut self) -> Self {
        self.strict = true;
        self
    }

    /// Attaches an ancestor-kind path to assertion failures.
    pub fn with_path(mut self, path: Vec<SyntaxKind>) -> Self {
        self.path = path;
        self
    }

    fn advance(&mut self) -> &mut Self {
        self.pos += 1;
        self
    }

    /// Positions the cursor on the node an assertion for `expected` should inspect.
    ///
    /// Lenient cursors skip trivia unless the assertion is itself about trivia.
    fn seek(&mut self, expected: Option<SyntaxKind>) {
        if self.strict || expected.is_some_and(|kind| kind.is_trivia()) {
            return;
        }
        while let Some(node) = self.nodes.get(self.pos)
            && node.kind().is_trivia()
        {
            self.pos += 1;
        }
    }

    /// Verifies and consumes the next significant leaf node.
    #[track_caller]
    pub fn assert_next(&mut self, kind: SyntaxKind, text: &str) -> &mut Self {
        self.seek(Some(kind));
        let node = self
            .nodes
            .get(self.pos)
            .or_else(|| panic!("No more nodes at {:?}. Expected: {kind:?}", self.path))
            .cloned()
            .unwrap();

        assert_eq!(
            node.kind(),
            kind,
            "expected: {:?}, got: {:?} at {:?} ({node:?})",
            kind,
            node.kind(),
            self.path,
        );
        assert_eq!(
            node.text(),
            text,
            "expected: {:?}, got: {:?} at {:?} ({node:?})",
            text,
            node.text(),
            self.path
        );

        self.advance();
        self
    }

    /// Verifies and consumes one warning node with the expected code.
    #[track_caller]
    pub fn assert_next_warning(&mut self, warning: ErrorCode) -> &mut Self {
        self.seek(None);
        let node = self
            .nodes
            .get(self.pos)
            .or_else(|| {
                panic!(
                    "No more nodes at {:?}. Expected warning: {warning:?}",
                    self.path
                )
            })
            .cloned()
            .unwrap();

        assert_eq!(
            node.kind(),
            SyntaxKind::Error,
            "Expected a warning, got {:?} at {:?}",
            node.kind(),
            self.path
        );

        let warnings = node.warnings();
        assert_eq!(
            warnings.len(),
            1,
            "Expected one warning, got {} warnings at {:?}",
            warnings.len(),
            self.path
        );
        assert_eq!(
            warnings[0].code,
            Some(&warning),
            "Expected a warning with code {:?}, got {:?} at {:?}",
            warning,
            warnings[0].code,
            self.path
        );

        self.advance();

        self
    }

    /// Marks all remaining siblings as deliberately ignored.
    pub fn move_to_end(&mut self) {
        self.pos = self.nodes.len();
    }

    /// Verifies and consumes one error node with the expected code.
    #[track_caller]
    pub fn assert_next_error(&mut self, error: ErrorCode) -> &mut Self {
        self.seek(None);
        let node = self
            .nodes
            .get(self.pos)
            .or_else(|| {
                panic!(
                    "No more nodes at {:?}. Expected error: {error:?}",
                    self.path
                )
            })
            .cloned()
            .unwrap();

        assert_eq!(
            node.kind(),
            SyntaxKind::Error,
            "Expected an error, got {:?} at {:?}",
            node.kind(),
            self.path
        );

        let errors = node.errors();
        assert_eq!(
            errors.len(),
            1,
            "Expected an error, got {} errors at {:?}",
            errors.len(),
            self.path
        );
        assert_eq!(
            errors[0].code,
            Some(&error),
            "Expected an error with code {:?}, got {:?} at {:?}",
            error,
            errors[0].code,
            self.path
        );

        self.advance();

        self
    }

    /// Verifies the next inner node and delegates assertions over its children.
    #[track_caller]
    pub fn assert_next_children(
        &mut self,
        kind: SyntaxKind,
        test_children: impl FnOnce(&mut Self),
    ) -> &mut Self {
        self.seek(Some(kind));
        let node = self
            .nodes
            .get(self.pos)
            .or_else(|| panic!("No more nodes at {:?}. Expected: {kind:?}", self.path))
            .cloned()
            .unwrap();

        assert_eq!(
            node.kind(),
            kind,
            "expected: {:?}, got: {:?} at {:?} ({})",
            kind,
            node.kind(),
            self.path,
            node.to_text(),
        );

        let children = node.children().cloned().collect::<Vec<_>>();
        let mut tester = NodesTester::new(children)
            .with_path(self.path.iter().copied().chain(vec![kind]).collect());
        tester.strict = self.strict;

        test_children(&mut tester);
        self.advance();

        self
    }

    /// Verifies that the sibling sequence has been fully consumed.
    ///
    /// Lenient cursors ignore trailing trivia.
    #[track_caller]
    pub fn assert_end(&mut self) {
        self.seek(None);
        assert_eq!(
            self.pos,
            self.nodes.len(),
            "Not all nodes were consumed. at {:?}. Remaining: {:#?}",
            self.path,
            &self.nodes[self.pos..]
        );
    }
}

/// Asserts the structure and content of the concrete syntax tree parsed from source.
///
/// # Purpose
///
/// `assert_parse_tree!` declaratively specifies the expected lossless tree. It recursively
/// matches node kinds and token text, including trivia and recovery diagnostics.
///
/// This macro is primarily useful in parser/unit tests where you want to:
/// - Assert nodes and their nested children are present in expected order.
/// - Assert leaf tokens have expected text content.
/// - Assert presence of parser errors and warnings at specific nodes.
///
///
/// # Syntax Overview
///
/// ```ignore
/// assert_parse_tree!(
///     "source code string",
///     RootNodeKind [            // Node with children
///         ChildNodeKind1 ( "token_text" )  // Leaf node with exact text
///         ChildNodeKind2 [                  // Nested node with children
///             ...
///         ]
///         Warn(WARNING_CODE)               // Warning node with an error code enum or const
///         Error(ERROR_CODE)                // Error node with an error code enum or const
///         ...                             // Ellipsis to skip remaining children in this subtree
///     ]
/// );
/// ```
///
/// - **Root node**: The first argument is the source code string to parse.
/// - **Nodes with children**: Use `KindName [ ... ]` where `KindName` is a variant of your `SyntaxKind` enum.
/// - **Leaf tokens**: Use `KindName("token_text")` where the string is the exact matched source token text.
/// - **Warnings and errors**: Use `Warn(WARNING_CODE)` and `Error(ERROR_CODE)` where the code is a known error/warning enum or constant.
/// - **Fixed-text tokens**: Punctuation and keywords have one possible lexeme, so the text may be
///   omitted: `Lt` means `Lt("<")` and `WhereKW` means `WhereKW("where")` (see
///   [`SyntaxKind::fixed_text`]). Using a bare kind without fixed text is a compile error.
/// - **Single-leaf nodes**: `NamedType(Ident "Foo")` is shorthand for `NamedType [ Ident("Foo") ]`.
/// - **Ellipsis (`...`)**: Use to ignore remaining children in a node subtree (useful to reduce test verbosity).
///   It must be the last item in its node.
/// - **Trivia**: By default whitespace and comments are skipped. A test may still assert them
///   explicitly, e.g. `WhiteSpace(" ")` or `Comment("// x")`, and then the next node must be exactly
///   that trivia. Starting the invocation with `strict:` (`assert_parse_tree!(strict: "src", ...)`)
///   makes every trivia node, including leading and trailing trivia, mandatory.
///
///
/// # Notes
///
/// - `KindName` must be a variant of your `SyntaxKind` enum (without the `SyntaxKind::` prefix).
/// - Leaf nodes *must* specify the exact token text as a string literal.
/// - `Warn` and `Error` are reserved special nodes recognized by the macro for diagnostics.
/// - The macro performs strict ordering checks: children must appear in exact order as specified.
///
///
/// # Example: Simple function call
///
/// ```rust
/// compose_syntax::test_utils::assert_parse_tree!(
///     "f(a, b: c)",
///     FuncCall [
///         Ident("f")
///         Args [
///             LeftParen("(")
///             Ident("a")
///             Comma(",")
///             Named [ Ident("b") Colon(":") Ident("c") ]
///             RightParen(")")
///         ]
///     ]
/// );
/// ```
///
/// # Example: Error recovery with warnings and errors
///
/// ```rust
/// compose_syntax::test_utils::assert_parse_tree!(
///     r#"
///     f(a, b, c
///         1 + 2
///     "#,
///     FuncCall [
///         Ident("f")
///         Args [
///             LeftParen("(")
///             Ident("a")
///             Comma(",")
///             Ident("b")
///             Comma(",")
///             Ident("c")
///             Error(compose_error_codes::E0009_ARGS_MISSING_COMMAS)
///             Binary [
///                 Int("1")
///                 Plus("+")
///                 Int("2")
///             ]
///             Error(compose_error_codes::E0001_UNCLOSED_DELIMITER)
///         ]
///     ]
/// );
/// ```
///
/// # Example: Fixed-text tokens, single-leaf nodes, and trivia
///
/// ```rust
/// compose_syntax::test_utils::assert_parse_tree!(
///     strict: "(a )",
///     Parenthesized [
///         LeftParen
///         Ident("a")
///         WhiteSpace(" ")
///         RightParen
///     ]
/// );
/// ```
///
/// # Example: Skipping subtree content
///
/// ```rust
/// compose_syntax::test_utils::assert_parse_tree!(
///     "{ mut a => a }",
///     Lambda [
///         LeftBrace("{")
///         Params [
///             Param [
///                 MutKW("mut")
///                 Ident("a")
///             ]
///         ]
///         ...
///     ]
/// );
/// ```
///
/// # Common mistakes
///
/// - Forgetting to provide the exact token text string for leaf nodes results in a compile error.
/// - Using `Warn` or `Error` as `SyntaxKind` variants inside children nodes causes errors; they must use the special macro arms.
///
/// # See also
/// - [`SyntaxKind`] enum variants — the node/kind names used in this macro.
/// - Parser error codes for `Warn` and `Error` nodes.
/// - [`NodesTester`] struct for underlying test traversal and assertions.
#[macro_export]
macro_rules! assert_parse_tree {
    // Entry points. `strict:` requires trivia to be asserted explicitly.
    (strict: $src:expr, $($tree:tt)+) => {{
        let nodes = $crate::test_utils::test_parse($src).to_children();
        let mut p = $crate::test_utils::NodesTester::new(nodes).strict();
        $crate::test_utils::assert_parse_tree!(@seq p, $($tree)+);
    }};

    ($src:expr, $($tree:tt)+) => {{
        let nodes = $crate::test_utils::test_parse($src).to_children();
        let mut p = $crate::test_utils::NodesTester::new(nodes);
        $crate::test_utils::assert_parse_tree!(@seq p, $($tree)+);
    }};

    // End
    (@seq $parser:ident,) => {
        $parser.assert_end();
    };

    // Deliberately ignore the remaining children; must be last.
    (@seq $parser:ident, ...) => {
        $parser.move_to_end();
    };

    (@seq $parser:ident, ... $($rest:tt)+) => {
        compile_error!("`...` skips all remaining children, so it must be the last item in its node");
    };

    // Warning node
    (@seq $parser:ident, Warn ( $code:expr ) $($rest:tt)*) => {
        $parser.assert_next_warning($code);
        $crate::test_utils::assert_parse_tree!(@seq $parser, $($rest)*);
    };

    // Error node
    (@seq $parser:ident, Error ( $code:expr ) $($rest:tt)*) => {
        $parser.assert_next_error($code);
        $crate::test_utils::assert_parse_tree!(@seq $parser, $($rest)*);
    };

    // Node with children
    (@seq $parser:ident, $kind:ident [ $($children:tt)+ ] $($rest:tt)*) => {
        $parser.assert_next_children($crate::SyntaxKind::$kind, |p| {
            $crate::test_utils::assert_parse_tree!(@seq p, $($children)+);
        });
        $crate::test_utils::assert_parse_tree!(@seq $parser, $($rest)*);
    };

    // Node whose only child is a leaf: `Node(Leaf "text")` is `Node [ Leaf("text") ]`.
    (@seq $parser:ident, $kind:ident ( $leaf:ident $text:literal ) $($rest:tt)*) => {
        $parser.assert_next_children($crate::SyntaxKind::$kind, |p| {
            $crate::test_utils::assert_parse_tree!(@seq p, $leaf($text));
        });
        $crate::test_utils::assert_parse_tree!(@seq $parser, $($rest)*);
    };

    // Leaf node with explicit text
    (@seq $parser:ident, $kind:ident ( $text:expr ) $($rest:tt)*) => {
        $parser.assert_next($crate::SyntaxKind::$kind, $text);
        $crate::test_utils::assert_parse_tree!(@seq $parser, $($rest)*);
    };

    // Leaf token with a fixed lexeme (`Lt`, `LetKW`, ...); rejected at compile time otherwise.
    (@seq $parser:ident, $kind:ident $($rest:tt)*) => {
        $parser.assert_next(
            $crate::SyntaxKind::$kind,
            const {
                match $crate::SyntaxKind::$kind.fixed_text() {
                    Some(text) => text,
                    None => panic!(
                        "this kind has no fixed text; write it as `Kind(\"text\")` or `Kind [ ... ]`"
                    ),
                }
            },
        );
        $crate::test_utils::assert_parse_tree!(@seq $parser, $($rest)*);
    };
}

pub use assert_parse_tree;

#[extension(pub trait LexerAssert)]
/// Fluent assertions over one lexer's complete token stream.
impl<'a> Lexer<'a> {
    fn assert_next(&mut self, kind: SyntaxKind, text: &str, range: Range<usize>) -> &mut Lexer<'a> {
        assert_eq!(
            self.next(),
            (
                kind,
                SyntaxNode::leaf(kind, text, Span::new(self.file_id, range))
            )
        );
        self
    }

    fn assert_next_error(
        &mut self,
        kind: SyntaxKind,
        message: &str,
        text: &str,
        range: Range<usize>,
    ) -> &mut Lexer<'a> {
        assert_eq!(
            self.next(),
            (
                kind,
                SyntaxNode::error(
                    SyntaxError::new(message, Span::new(self.file_id, range)),
                    text
                )
            )
        );
        self
    }

    fn assert_end(&mut self, index: usize) -> &mut Lexer<'a> {
        assert_eq!(
            self.next(),
            (
                SyntaxKind::End,
                SyntaxNode::leaf(SyntaxKind::End, "", Span::new(self.file_id, index..index))
            )
        );
        self
    }
}
/// Asserts that the token stream produced by the lexer exactly matches a sequence of expected tokens.
///
/// This macro is designed for testing your lexer. It verifies that each token is correctly
/// identified and assigned the right text and span (`Range`), and that errors are reported as expected.
///
/// # Usage
///
/// The macro takes the source code as the first argument, followed by a list of expected tokens.
/// Each token must be specified in the format:
///
/// ```ignore
/// TokenKind("text", start..end)
/// ```
///
/// Error tokens use a special syntax:
///
/// ```ignore
/// !Error("message", "source", range)
/// ```
///
/// # Examples
///
/// Basic token matching:
///
/// ```rust
/// # use compose_syntax::assert_tokens;
///
/// assert_tokens!(
///     "1.method()",
///     Int("1", 0..1)
///     Dot(".", 1..2)
///     Ident("method", 2..8)
///     LeftParen("(", 8..9)
///     RightParen(")", 9..10)
/// );
/// ```
///
/// Unterminated string with error:
///
/// ```rust
/// # use compose_syntax::assert_tokens;
///
/// assert_tokens!(
///     "\"abc",
///     !Error("unclosed string", "\"abc", 0..4)
/// );
/// ```
///
/// Float literal with exponent:
///
/// ```rust
/// # use compose_syntax::assert_tokens;
///
/// assert_tokens!("1.0e1", Float("1.0e1", 0..5));
/// assert_tokens!("1.0e-1", Float("1.0e-1", 0..6));
/// ```
///
/// # Error Handling
///
/// If a token is incorrectly specified (e.g. an error is missing fields), a helpful
/// compile-time error is emitted to guide correct macro usage:
///
/// ```ignore
/// assert_tokens!(
///     "abc",
///     !Error("some msg") // ❌ Compile-time error: missing text and range
/// );
/// ```
///
/// # Implementation Notes
///
/// Internally, this macro expands into a recursive sequence of assertions on a `Lexer`.
/// It ensures that the entire token stream is consumed, and provides detailed failure messages
/// if any token mismatches occur.
///
/// # See Also
///
/// - [`SyntaxKind`] — The enum used to represent token types
/// - [`assert_parse_tree`] — For testing parser output instead of lexer output
#[macro_export]
macro_rules! assert_tokens {
    // Entry point
    ($src:expr, $($tokens:tt)+) => {{
        use $crate::test_utils::LexerAssert;
        let file_id = $crate::test_utils::test_file_id();
        let mut lexer = $crate::Lexer::new($src, file_id);
        $crate::assert_tokens!(@seq lexer, $($tokens)+);
    }};

    // error
    (@seq $lexer:ident, !Error ( $message:expr, $text:expr, $range:expr ) $($rest:tt)*) => {
        $lexer.assert_next_error($crate::SyntaxKind::Error, $message, $text, $range);
        $crate::assert_tokens!(@seq $lexer, $($rest)*);
    };

    // Leaf token
    (@seq $lexer:ident, !Error ( $($tt:tt)* ) $($rest:tt)*) => {
        compile_error!(concat!("Leaf node `Error` must provide a message, source text and a range, like `Error(\"message\", \"source text\", range)`."))
    };

    // Leaf token
    (@seq $lexer:ident, $kind:ident ( $text:expr, $range:expr ) $($rest:tt)*) => {
        $lexer.assert_next($crate::SyntaxKind::$kind, $text, $range);
        $crate::assert_tokens!(@seq $lexer, $($rest)*);
    };

    // Incomplete token
    (@seq $lexer:ident, $kind:ident $($rest:tt)*) => (
        $crate::SyntaxKind::$kind;
        compile_error!(concat!("Incomplete token `", stringify!($kind), "` must provide a text and a range, like `", stringify!($kind), "(\"text\", range)`."))
    );

    // End
    (@seq $lexer:ident,) => {
        $lexer.assert_end($lexer.cursor());
    };
}

pub use assert_tokens;

#[cfg(test)]
mod tests {

    #[test]
    fn fixed_text_tokens_and_single_leaf_nodes_need_no_text() {
        assert_parse_tree!(
            "f(a)",
            FuncCall [
                Ident("f")
                Args [
                    LeftParen
                    Ident("a")
                    RightParen
                ]
            ]
        );
        assert_parse_tree!("(a)", Parenthesized [ LeftParen Ident("a") RightParen ]);
    }

    #[test]
    fn lenient_mode_allows_asserting_selected_trivia() {
        assert_parse_tree!(
            "(a )",
            Parenthesized [
                LeftParen
                Ident("a")
                WhiteSpace(" ")
                RightParen
            ]
        );
    }

    #[test]
    fn strict_mode_accepts_fully_specified_trivia() {
        assert_parse_tree!(
            strict: "(a )",
            Parenthesized [
                LeftParen
                Ident("a")
                WhiteSpace(" ")
                RightParen
            ]
        );
    }

    #[test]
    #[should_panic(expected = "expected: RightParen")]
    fn strict_mode_rejects_unlisted_trivia() {
        assert_parse_tree!(
            strict: "(a )",
            Parenthesized [ LeftParen Ident("a") RightParen ]
        );
    }

    #[test]
    #[should_panic(expected = "expected: WhiteSpace")]
    fn asserted_trivia_must_be_present() {
        assert_parse_tree!(
            "(a)",
            Parenthesized [ LeftParen Ident("a") WhiteSpace(" ") RightParen ]
        );
    }

    #[test]
    fn trailing_ellipsis_ignores_remaining_children() {
        assert_parse_tree!("(a)", Parenthesized [ LeftParen ... ]);
    }
}
