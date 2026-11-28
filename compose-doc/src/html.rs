//! HTML rendering for documentation pages and the website.
//!
//! [`highlight_html`] colors one Compose source with the compiler's own
//! classifier, the one the language server's semantic tokens use, so a rendered
//! page colors code exactly as the playground does. [`markdown_to_html`] renders a
//! Markdown document, normally one [`transform_markdown`](crate::transform_markdown)
//! has already filled in, and highlights its Compose fences the same way.

use compose_syntax::Source;
use pulldown_cmark::{CodeBlockKind, Event, Options, Parser, Tag, TagEnd};

/// Renders Compose source as a highlighted `<pre class="compose"><code>` block.
///
/// Every highlighted token is a `<span class="hl-TAG">` element, plus
/// `hl-declaration` where the token declares a name. The output ends with a
/// newline, and all source text is HTML-escaped.
#[must_use]
pub fn highlight_html(text: &str) -> String {
    let source = Source::from_string("highlight.cmps", text);
    let highlights = compose_syntax::highlight(source.root_node());
    let mut out = String::from("<pre class=\"compose\"><code>");
    let mut at = 0;
    for highlight in &highlights {
        escape(&text[at..highlight.range.start], &mut out);
        out.push_str("<span class=\"hl-");
        out.push_str(highlight.tag.name());
        if highlight.declaration {
            out.push_str(" hl-declaration");
        }
        out.push_str("\">");
        escape(&text[highlight.range.clone()], &mut out);
        out.push_str("</span>");
        at = highlight.range.end;
    }
    escape(&text[at..], &mut out);
    out.push_str("</code></pre>\n");
    out
}

/// Renders Markdown as an HTML fragment.
///
/// Fences whose language is `compose` render as [`highlight_html`] does; every
/// other fence and all prose render as `CommonMark` with tables, strikethrough,
/// and footnotes. Raw HTML in the input passes through unchanged, so the input
/// must be trusted.
#[must_use]
pub fn markdown_to_html(markdown: &str) -> String {
    let options =
        Options::ENABLE_TABLES | Options::ENABLE_STRIKETHROUGH | Options::ENABLE_FOOTNOTES;
    let mut events = Vec::new();
    // Text of the Compose fence being collected, if one is open.
    let mut compose: Option<String> = None;
    for event in Parser::new_ext(markdown, options) {
        match (&mut compose, event) {
            (None, Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(info))))
                if info.split_whitespace().next() == Some("compose") =>
            {
                compose = Some(String::new());
            }
            (Some(text), Event::Text(chunk)) => text.push_str(&chunk),
            (Some(text), Event::End(TagEnd::CodeBlock)) => {
                events.push(Event::Html(highlight_html(text).into()));
                compose = None;
            }
            (_, event) => events.push(event),
        }
    }
    let mut out = String::new();
    pulldown_cmark::html::push_html(&mut out, events.into_iter());
    out
}

/// Appends `text` to `out` with HTML-significant characters escaped.
fn escape(text: &str, out: &mut String) {
    for ch in text.chars() {
        match ch {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            '"' => out.push_str("&quot;"),
            ch => out.push(ch),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn highlight_escapes_text_and_wraps_tokens() {
        assert_eq!(
            highlight_html("fn f() { 1 < 2 }"),
            "<pre class=\"compose\"><code><span class=\"hl-keyword\">fn</span> \
             <span class=\"hl-function hl-declaration\">f</span>() { \
             <span class=\"hl-number\">1</span> <span class=\"hl-operator\">&lt;</span> \
             <span class=\"hl-number\">2</span> }</code></pre>\n"
        );
    }

    #[test]
    fn markdown_highlights_compose_fences_only() {
        let html =
            markdown_to_html("# Title\n\n```compose\nlet a = 1;\n```\n\n```text\na < b\n```\n");
        assert!(html.starts_with(
            "<h1>Title</h1>\n<pre class=\"compose\"><code><span class=\"hl-keyword\">let</span>"
        ));
        assert!(html.contains("<pre><code class=\"language-text\">a &lt; b\n</code></pre>"));
    }
}
