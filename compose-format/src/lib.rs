#![doc = include_str!("../README.md")]
mod config;
mod document;
mod layout;

use compose_syntax::{Source, SyntaxKind as K, SyntaxNode};
pub use config::{options_for_path, package_directory};
use std::ops::Range;

#[derive(Clone, Copy, Debug)]
pub struct Options {
    /// Preferred maximum line width used when choosing group breaks.
    pub max_width: usize,
}
impl Default for Options {
    fn default() -> Self {
        Self { max_width: 100 }
    }
}

#[derive(Debug)]
pub enum Error {
    /// The input does not form a valid Compose syntax tree.
    Syntax(String),
    /// A formatting-region directive is unmatched or otherwise invalid.
    Directive(String),
    /// Formatter settings could not be loaded or validated.
    Configuration(String),
    /// The formatted output did not preserve the checked syntax signature.
    Preservation,
}
impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Syntax(message) => write!(f, "cannot format source with syntax errors: {message}"),
            Self::Directive(message) => write!(f, "invalid formatting directive: {message}"),
            Self::Configuration(message) => write!(f, "formatter configuration: {message}"),
            Self::Preservation => f.write_str("formatting would change program structure or comment attachment; source left unchanged"),
        }
    }
}
impl std::error::Error for Error {}

/// Format valid syntax and verify the result before it can be applied.
///
/// # Errors
/// Rejects malformed syntax, invalid directives/options, or output that would
/// change program structure or comment attachment.
pub fn format(text: &str, options: Options) -> Result<String, Error> {
    if options.max_width == 0 {
        return Err(Error::Configuration("max_width must be positive".into()));
    }
    let source = Source::from_string("formatter", text);
    if let Some(error) = source.root_node().errors().first() {
        return Err(Error::Syntax(error.message.to_string()));
    }
    let newline = text.find('\n').map_or("\n", |i| {
        if i > 0 && text.as_bytes()[i - 1] == b'\r' {
            "\r\n"
        } else {
            "\n"
        }
    });
    let protected = protected_ranges(&source)?;
    let doc = layout::Formatter::new(options.max_width, text, &protected).node(source.root_node());
    let mut output = document::render(&doc, options.max_width, newline);
    if !output.is_empty() && protected.last().is_none_or(|r| r.end != text.len()) {
        while output.ends_with(['\n', '\r']) {
            output.pop();
        }
        output.push_str(newline);
    }
    let checked = Source::from_string("formatter-output", output.clone());
    if !checked.root_node().errors().is_empty()
        || signature(source.root_node(), text) != signature(checked.root_node(), &output)
    {
        return Err(Error::Preservation);
    }
    Ok(output)
}

/// Syntax shape used to prove formatting preserved tokens and comment attachment.
#[derive(Debug, PartialEq, Eq)]
struct Signature {
    /// Syntax kind of this node.
    kind: K,
    /// Exact token spelling; branch nodes have empty text.
    text: String,
    /// Whether a comment token follows code on its source line.
    inline_comment: Option<bool>,
    /// Significant child signatures in source order.
    children: Vec<Self>,
}

/// Builds the preservation signature for one syntax subtree.
fn signature(node: &SyntaxNode, text: &str) -> Signature {
    let inline_comment =
        if matches!(node.kind(), K::Comment | K::DocComment) && node.text().starts_with("//") {
            node.span().range().map(|span| {
                let start = text[..span.start].rfind('\n').map_or(0, |i| i + 1);
                !text[start..span.start].trim().is_empty()
            })
        } else {
            None
        };
    Signature {
        kind: node.kind(),
        text: node.text().to_string(),
        inline_comment,
        children: node
            .children()
            .filter(|child| !matches!(child.kind(), K::WhiteSpace | K::LineBreak | K::Comma))
            .map(|child| signature(child, text))
            .collect(),
    }
}

/// Collects leaf tokens from a syntax subtree in source order.
fn collect_leaves<'a>(node: &'a SyntaxNode, out: &mut Vec<&'a SyntaxNode>) {
    if node.children().len() == 0 {
        out.push(node);
    } else {
        for child in node.children() {
            collect_leaves(child, out);
        }
    }
}

/// Computes merged source ranges controlled by standalone format directives.
fn protected_ranges(source: &Source) -> Result<Vec<Range<usize>>, Error> {
    let mut ranges = directive_ranges(source)?;
    for range in &mut ranges {
        widen_to_statement_boundaries(source, range);
    }
    Ok(merge_ranges(ranges))
}

/// Scans standalone comment tokens into raw directive ranges.
fn directive_ranges(source: &Source) -> Result<Vec<Range<usize>>, Error> {
    let text = source.text();
    let mut tokens = Vec::new();
    collect_leaves(source.root_node(), &mut tokens);
    let mut depth = 0;
    let mut start = 0;
    let mut ranges = Vec::new();
    for token in tokens {
        if token.kind() != K::Comment {
            continue;
        }
        let Some(span) = token.span().range() else {
            continue;
        };
        let line_start = text[..span.start].rfind('\n').map_or(0, |i| i + 1);
        if !text[line_start..span.start].trim().is_empty() {
            continue;
        }
        match token.text().trim_end() {
            "// fmt: off" => {
                if depth == 0 {
                    start = line_start;
                }
                depth += 1;
            }
            "// fmt: on" => {
                if depth == 0 {
                    return Err(Error::Directive(format!(
                        "unopened region at byte {}",
                        span.start
                    )));
                }
                depth -= 1;
                if depth == 0 {
                    ranges.push(
                        start
                            ..text[span.end..]
                                .find('\n')
                                .map_or(text.len(), |i| span.end + i + 1),
                    );
                }
            }
            _ => {}
        }
    }
    if depth > 0 {
        ranges.push(start..text.len());
    }
    Ok(ranges)
}

/// Widens a disabled region until it owns complete syntax children and lines.
fn widen_to_statement_boundaries(source: &Source, range: &mut Range<usize>) {
    let text = source.text();
    loop {
        let before = range.clone();
        let container = statement_container(source.root_node(), range, text.len());
        for node in container
            .children()
            .filter(|node| !matches!(node.kind(), K::WhiteSpace | K::LineBreak))
        {
            if let Some(span) = node.span().range()
                && span.start < range.end
                && span.end > range.start
            {
                range.start = range.start.min(span.start);
                range.end = range.end.max(span.end);
            }
        }
        range.start = text[..range.start].rfind('\n').map_or(0, |index| index + 1);
        if range.end > 0 && !text[..range.end].ends_with('\n') {
            range.end = text[range.end..]
                .find('\n')
                .map_or(text.len(), |index| range.end + index + 1);
        }
        if *range == before {
            break;
        }
    }
}

/// Coalesces overlapping or adjacent protected ranges in source order.
fn merge_ranges(ranges: Vec<Range<usize>>) -> Vec<Range<usize>> {
    let mut merged: Vec<Range<usize>> = Vec::new();
    for range in ranges {
        if let Some(last) = merged.last_mut().filter(|last| range.start <= last.end) {
            last.end = last.end.max(range.end);
        } else {
            merged.push(range);
        }
    }
    merged
}

/// Finds the narrowest statement-like container enclosing a protected range.
fn statement_container<'a>(
    root: &'a SyntaxNode,
    range: &Range<usize>,
    length: usize,
) -> &'a SyntaxNode {
    /// Searches children before accepting the current enclosing construct.
    fn search<'a>(node: &'a SyntaxNode, range: &Range<usize>) -> Option<&'a SyntaxNode> {
        for child in node.children() {
            if let Some(container) = search(child, range) {
                return Some(container);
            }
        }
        if matches!(
            node.kind(),
            K::CodeBlock
                | K::Lambda
                | K::ModuleDecl
                | K::ImplBlock
                | K::InterfaceDecl
                | K::ExtensionDecl
        ) {
            let start_kind = if node.kind() == K::Lambda {
                K::Arrow
            } else {
                K::LeftBrace
            };
            let start = node
                .children()
                .find(|n| n.kind() == start_kind)?
                .span()
                .range()?
                .end;
            let end = node
                .children()
                .rev()
                .find(|n| n.kind() == K::RightBrace)?
                .span()
                .range()?
                .start;
            if start <= range.start && end >= range.end {
                return Some(node);
            }
        }
        None
    }
    debug_assert!(range.end <= length);
    search(root, range).unwrap_or(root)
}
