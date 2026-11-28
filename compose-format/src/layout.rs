//! CST-to-document layout rules for Compose syntax.

use crate::document::Doc;
use compose_syntax::{SyntaxKind as K, SyntaxNode};

/// CST formatter carrying source text and formatting-disabled ranges.
pub(crate) struct Formatter<'a> {
    /// Preferred maximum output width.
    width: usize,
    /// Original source used when copying protected regions.
    source: &'a str,
    /// Source ranges that must be emitted byte-for-byte.
    protected: &'a [std::ops::Range<usize>],
}

/// Whitespace policy for a sequence of syntax children.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Mode {
    /// Preserve expression adjacency and use spaces where required.
    Inline,
    /// Place successive statement-like children on separate lines.
    Statements,
}

/// Reports whether a syntax kind carries no semantic text.
const fn trivia(kind: K) -> bool {
    matches!(kind, K::WhiteSpace | K::LineBreak)
}
/// Reports whether a syntax kind is a source comment.
const fn comment(kind: K) -> bool {
    matches!(kind, K::Comment | K::DocComment)
}
/// Returns the first significant leaf kind in a subtree.
fn first(node: &SyntaxNode) -> K {
    node.children()
        .find(|n| !trivia(n.kind()))
        .map_or_else(|| node.kind(), first)
}
/// Returns the last significant leaf kind in a subtree.
fn last(node: &SyntaxNode) -> K {
    node.children()
        .rev()
        .find(|n| !trivia(n.kind()))
        .map_or_else(|| node.kind(), last)
}

impl<'a> Formatter<'a> {
    /// Creates a formatter for one source file and its protected ranges.
    pub(crate) const fn new(
        width: usize,
        source: &'a str,
        protected: &'a [std::ops::Range<usize>],
    ) -> Self {
        Self {
            width,
            source,
            protected,
        }
    }
    /// Lowers one syntax subtree into the document algebra.
    pub(crate) fn node(&self, node: &SyntaxNode) -> Doc {
        let children: Vec<_> = node.children().collect();
        if children.is_empty() {
            return Doc::text(node.text().to_string());
        }
        match node.kind() {
            K::Code => self.sequence(&children, Mode::Statements),
            K::CodeBlock => self.braces(&children, false, true, true),
            K::Lambda => self.lambda(&children),
            K::Bounds => self.bounds(&children),
            K::ClassDecl
            | K::InterfaceDecl
            | K::ImplBlock
            | K::ExtensionDecl
            | K::ModuleDecl
            | K::MatchExpression => self.braces(
                &children,
                node.kind() == K::ClassDecl || node.kind() == K::MatchExpression,
                true,
                true,
            ),
            K::ClassLiteral => self.braces(&children, true, false, true),
            K::UseTreeGroup | K::ModuleImport => self.braces(&children, true, false, false),
            K::Args
            | K::Params
            | K::TypeArgs
            | K::TypeParams
            | K::FunctionTypeParameters
            | K::Array
            | K::Destructuring => {
                if let Some(open) = children.iter().position(|n| {
                    matches!(
                        n.kind(),
                        K::LeftParen | K::LeftBracket | K::LeftBrace | K::Lt
                    )
                }) {
                    self.delimited(&children, open, false, true, true)
                } else if node.kind() == K::Params {
                    self.list(&children).group(self.width)
                } else {
                    self.sequence(&children, Mode::Inline)
                }
            }
            K::Parenthesized | K::Condition | K::QualifiedType => {
                if let Some(open) = children
                    .iter()
                    .position(|n| matches!(n.kind(), K::LeftParen | K::LeftBracket | K::Lt))
                {
                    self.delimited(&children, open, false, false, true)
                } else {
                    self.sequence(&children, Mode::Inline)
                }
            }
            K::Binary => self.binary(&children),
            K::Unary => {
                let significant: Vec<_> = children
                    .iter()
                    .copied()
                    .filter(|n| !trivia(n.kind()))
                    .collect();
                if significant.len() == 2 && !significant.iter().any(|n| comment(n.kind())) {
                    Doc::concat(significant.iter().map(|n| self.node(n)))
                } else {
                    self.sequence(&children, Mode::Inline)
                }
            }
            K::FieldAccess | K::FuncCall | K::IndexAccess => self.chain(node, &children),
            _ => self.sequence(&children, Mode::Inline),
        }
    }

    /// Formats a brace-delimited construct, falling back for incomplete syntax.
    fn braces(&self, children: &[&SyntaxNode], list: bool, forced: bool, padded: bool) -> Doc {
        if let Some(open) = children.iter().position(|n| n.kind() == K::LeftBrace) {
            self.delimited(children, open, forced, list, padded)
        } else {
            self.sequence(children, Mode::Inline)
        }
    }

    /// Formats one matched delimiter pair and its optional prefix and suffix.
    fn delimited(
        &self,
        nodes: &[&SyntaxNode],
        open: usize,
        forced: bool,
        list: bool,
        padded: bool,
    ) -> Doc {
        let close_kind = match nodes[open].kind() {
            K::LeftBrace => K::RightBrace,
            K::LeftParen => K::RightParen,
            K::LeftBracket => K::RightBracket,
            _ => K::Gt,
        };
        let Some(close) = nodes.iter().rposition(|n| n.kind() == close_kind) else {
            return self.sequence(nodes, Mode::Inline);
        };
        let contents = &nodes[open + 1..close];
        let nonempty = contents.iter().any(|n| !trivia(n.kind()));
        let braces = nodes[open].kind() == K::LeftBrace;
        let mut docs = Vec::new();
        if open > 0 {
            docs.push(self.sequence(&nodes[..open], Mode::Inline));
            if braces
                || matches!(
                    last(nodes[open - 1]),
                    K::IfKW | K::WhileKW | K::MatchKW | K::ForKW
                )
            {
                docs.push(Doc::text(" "));
            }
        }
        docs.push(self.node(nodes[open]));
        if nonempty {
            let body = if list {
                self.list(contents)
            } else {
                self.sequence(
                    contents,
                    if forced {
                        Mode::Statements
                    } else {
                        Mode::Inline
                    },
                )
            };
            let line = if forced {
                Doc::Hard
            } else {
                Doc::Line(if braces && padded { " " } else { "" })
            };
            let ends_hard = body.ends_hard();
            let opening_line = if Self::starts_inline_comment(contents) {
                Doc::text(" ")
            } else {
                line.clone()
            };
            docs.push(Doc::concat([opening_line, body]).nest());
            if !ends_hard {
                docs.push(line);
            }
        }
        docs.push(self.node(nodes[close]));
        if close + 1 < nodes.len() {
            if nodes[close + 1..]
                .iter()
                .find(|n| !trivia(n.kind()))
                .is_some_and(|n| n.kind() == K::Lambda)
            {
                docs.push(Doc::text(" "));
            }
            docs.push(self.sequence(&nodes[close + 1..], Mode::Inline));
        }
        let limit = if (nodes[open].kind() == K::LeftBracket || (braces && padded)) && !forced {
            self.width.saturating_mul(6) / 10
        } else {
            self.width
        };
        Doc::concat(docs).group(limit)
    }

    /// Formats comma-separated syntax and inserts trailing commas when broken.
    fn list(&self, nodes: &[&SyntaxNode]) -> Doc {
        let mut parts = Vec::new();
        let mut start = 0;
        for (i, node) in nodes.iter().enumerate() {
            if node.kind() == K::Comma {
                parts.push(self.sequence(&nodes[start..i], Mode::Inline));
                parts.push(Doc::text(","));
                if nodes[i + 1..].iter().any(|n| !trivia(n.kind())) {
                    parts.push(if Self::starts_inline_comment(&nodes[i + 1..]) {
                        Doc::text(" ")
                    } else {
                        Doc::Line(" ")
                    });
                }
                start = i + 1;
            }
        }
        let tail = &nodes[start..];
        if let Some(last) = tail
            .iter()
            .rposition(|n| !trivia(n.kind()) && !comment(n.kind()))
        {
            parts.push(self.sequence(&tail[..=last], Mode::Inline));
            parts.push(Doc::Broken(","));
            if tail[last + 1..].iter().any(|n| comment(n.kind())) {
                parts.push(if Self::starts_inline_comment(&tail[last + 1..]) {
                    Doc::text(" ")
                } else {
                    Doc::Hard
                });
                parts.push(self.sequence(&tail[last + 1..], Mode::Inline));
            }
        } else if tail.iter().any(|n| comment(n.kind())) {
            parts.push(self.sequence(tail, Mode::Inline));
        }
        Doc::concat(parts)
    }

    /// Reports whether the first significant child is a same-line line comment.
    fn starts_inline_comment(nodes: &[&SyntaxNode]) -> bool {
        for node in nodes {
            if trivia(node.kind()) {
                if node.text().contains('\n') {
                    return false;
                }
            } else {
                return comment(node.kind()) && node.text().starts_with("//");
            }
        }
        false
    }

    /// Formats a `where` clause as an indented bound list.
    fn bounds(&self, nodes: &[&SyntaxNode]) -> Doc {
        let rest: Vec<_> = nodes
            .iter()
            .copied()
            .filter(|n| n.kind() != K::WhereKW)
            .collect();
        Doc::concat([
            Doc::text("where"),
            Doc::concat([
                if Self::starts_inline_comment(&rest) {
                    Doc::text(" ")
                } else {
                    Doc::Hard
                },
                self.list(&rest),
            ])
            .nest(),
        ])
    }

    /// Formats a lambda header and chooses inline or statement body layout.
    fn lambda(&self, nodes: &[&SyntaxNode]) -> Doc {
        let Some(arrow) = nodes.iter().position(|n| n.kind() == K::Arrow) else {
            return self.braces(nodes, false, true, true);
        };
        let Some(close) = nodes.iter().rposition(|n| n.kind() == K::RightBrace) else {
            return self.sequence(nodes, Mode::Inline);
        };
        let body = &nodes[arrow + 1..close];
        let forced = body.iter().any(|n| {
            matches!(
                n.kind(),
                K::Semicolon
                    | K::LetBinding
                    | K::FnItem
                    | K::ClassDecl
                    | K::ExtensionDecl
                    | K::Assignment
                    | K::ReturnStatement
            ) || comment(n.kind())
        });
        let line = if forced { Doc::Hard } else { Doc::Line(" ") };
        let params = &nodes[1..arrow];
        let header = if params.iter().any(|n| !n.to_text().trim().is_empty()) {
            Doc::concat([
                Doc::text("{"),
                Doc::concat([
                    Doc::Line(" "),
                    self.sequence(params, Mode::Inline),
                    Doc::text(" =>"),
                ])
                .nest(),
            ])
            .group(self.width)
        } else {
            Doc::text("{ =>")
        };
        let body_doc = self.sequence(
            body,
            if forced {
                Mode::Statements
            } else {
                Mode::Inline
            },
        );
        let ends_hard = body_doc.ends_hard();
        Doc::concat([
            header,
            Doc::concat([
                if Self::starts_inline_comment(body) {
                    Doc::text(" ")
                } else {
                    line.clone()
                },
                body_doc,
            ])
            .nest(),
            if ends_hard { Doc::text("") } else { line },
            Doc::text("}"),
        ])
        .group(self.width.saturating_mul(6) / 10)
    }

    /// Flattens an uncommented binary tree into breakable operator continuations.
    fn binary(&self, nodes: &[&SyntaxNode]) -> Doc {
        /// Collects alternating operands and operators from nested binary nodes.
        fn collect<'a>(nodes: &[&'a SyntaxNode], out: &mut Vec<&'a SyntaxNode>) -> bool {
            for node in nodes.iter().copied().filter(|n| !trivia(n.kind())) {
                if comment(node.kind()) {
                    return false;
                }
                if node.kind() == K::Binary {
                    if !collect(&node.children().collect::<Vec<_>>(), out) {
                        return false;
                    }
                } else {
                    out.push(node);
                }
            }
            true
        }
        let mut significant = Vec::new();
        if collect(nodes, &mut significant) && significant.len() >= 3 && significant.len() % 2 == 1
        {
            let mut continuation = Vec::new();
            for [operator, operand] in significant[1..].as_chunks::<2>().0 {
                continuation.extend([
                    Doc::Line(" "),
                    self.node(operator),
                    Doc::text(" "),
                    self.node(operand),
                ]);
            }
            return Doc::concat([self.node(significant[0]), Doc::concat(continuation).nest()])
                .group(self.width);
        }
        self.sequence(nodes, Mode::Inline)
    }

    /// Flattens field/call/index chains and breaks before field suffixes.
    fn chain(&self, node: &SyntaxNode, nodes: &[&SyntaxNode]) -> Doc {
        /// Collects a chain base and its ordered suffix subtrees.
        fn collect<'a>(
            node: &'a SyntaxNode,
            suffixes: &mut Vec<(bool, Vec<&'a SyntaxNode>)>,
        ) -> &'a SyntaxNode {
            let children: Vec<_> = node.children().filter(|n| !trivia(n.kind())).collect();
            if matches!(node.kind(), K::FieldAccess | K::FuncCall | K::IndexAccess)
                && children.len() > 1
                && !children.iter().any(|n| comment(n.kind()))
            {
                let base = collect(children[0], suffixes);
                suffixes.push((node.kind() == K::FieldAccess, children[1..].to_vec()));
                base
            } else {
                node
            }
        }
        let mut suffixes = Vec::new();
        let base = collect(node, &mut suffixes);
        if !suffixes.iter().any(|(field, _)| *field) {
            // Index and ordinary call delimiters still own their indentation.
            if node.kind() == K::IndexAccess
                && let Some(open) = nodes.iter().position(|n| n.kind() == K::LeftBracket)
            {
                return self.delimited(nodes, open, false, false, true);
            }
            return self.sequence(nodes, Mode::Inline);
        }
        let mut docs = Vec::new();
        for (field, nodes) in suffixes {
            if field {
                docs.push(Doc::Line(""));
            }
            docs.push(self.sequence(&nodes, Mode::Inline));
        }
        Doc::concat([self.node(base), Doc::concat(docs).nest()])
            .group(self.width.saturating_mul(6) / 10)
    }

    /// Formats siblings while interpreting trivia, protected ranges, and mode.
    fn sequence(&self, nodes: &[&SyntaxNode], mode: Mode) -> Doc {
        let mut parts = Vec::new();
        let mut previous: Option<&SyntaxNode> = None;
        let mut newlines = 0;
        let mut skipped_until = 0;
        let mut after_raw = false;
        for node in nodes {
            let span = node.span().range();
            if span.as_ref().is_some_and(|span| span.end <= skipped_until) {
                continue;
            }
            if trivia(node.kind()) {
                let text = span.as_ref().map_or_else(
                    || node.text().as_str(),
                    |span| &self.source[span.start.max(skipped_until)..span.end],
                );
                newlines += text.bytes().filter(|b| *b == b'\n').count();
                continue;
            }
            if let Some(range) = self.protected.iter().find(|range| {
                span.as_ref()
                    .is_some_and(|span| range.start <= span.start && range.end >= span.end)
            }) {
                if previous.is_some() {
                    parts.push(Doc::Hard);
                    if newlines >= 2 {
                        parts.push(Doc::Hard);
                    }
                } else if after_raw && newlines > 0 {
                    parts.push(Doc::Hard);
                }
                parts.push(Doc::Raw(self.source[range.clone()].to_string()));
                skipped_until = range.end;
                previous = None;
                newlines = 0;
                after_raw = true;
                continue;
            }
            if after_raw && newlines > 0 {
                parts.push(Doc::Hard);
            }
            after_raw = false;
            if let Some(prev) = previous {
                let a = last(prev);
                let b = first(node);
                let line_comment = comment(prev.kind()) && prev.text().starts_with("//");
                let before_comment = comment(node.kind()) && newlines > 0;
                let statement_break = mode == Mode::Statements
                    && !matches!(b, K::Semicolon | K::Comma)
                    && !comment(node.kind());
                if line_comment
                    || before_comment
                    || statement_break
                    || node.kind() == K::Bounds
                    || (prev.kind() == K::Bounds && !(comment(node.kind()) && newlines == 0))
                {
                    parts.push(Doc::Hard);
                    if newlines >= 2 && mode == Mode::Statements {
                        parts.push(Doc::Hard);
                    }
                } else if Self::space(prev, node, a, b) {
                    parts.push(Doc::text(" "));
                }
            }
            parts.push(self.node(node));
            previous = Some(node);
            newlines = 0;
        }
        // A comment at the end of a sequence must not swallow the enclosing closer.
        if previous.is_some_and(|n| comment(n.kind()) && n.text().starts_with("//")) {
            parts.push(Doc::Hard);
        }
        Doc::concat(parts)
    }

    /// Reports whether two significant syntax nodes require separating space.
    fn space(prev: &SyntaxNode, node: &SyntaxNode, a: K, b: K) -> bool {
        if comment(prev.kind()) || comment(node.kind()) {
            return true;
        }
        if matches!(
            b,
            K::Comma
                | K::Semicolon
                | K::Colon
                | K::ColonColon
                | K::Dot
                | K::Question
                | K::RightParen
                | K::RightBracket
                | K::RightBrace
        ) {
            return false;
        }
        if matches!(a, K::ColonColon | K::Dot | K::LeftParen | K::LeftBracket) {
            return false;
        }
        if node.kind() == K::Args && b == K::LeftBrace {
            return true;
        }
        if matches!(
            node.kind(),
            K::TypeArgs | K::TypeParams | K::FunctionTypeParameters | K::Params | K::Args
        ) {
            return false;
        }
        if matches!(a, K::Ellipsis)
            || (matches!(a, K::Bang | K::Minus | K::Plus | K::Tilde) && prev.children().len() == 0)
                && matches!(node.kind(), K::Unary)
        {
            return false;
        }
        if matches!(a, K::Dots | K::DotsEq) || matches!(b, K::Dots | K::DotsEq) {
            return false;
        }
        if matches!(prev.kind(), K::LeftBrace) || node.kind() == K::RightBrace {
            return true;
        }
        if matches!(b, K::LeftParen) && !matches!(a, K::IfKW | K::WhileKW | K::MatchKW | K::ForKW) {
            return false;
        }
        if b == K::LeftBracket
            && matches!(node.kind(), K::LeftBracket)
            && matches!(a, K::Ident | K::RightParen | K::RightBracket)
        {
            return false;
        }
        if b == K::Gt || a == K::Lt {
            return false;
        }
        true
    }
}
