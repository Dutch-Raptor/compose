//! Rendering highlighted Compose source for documentation and the website.
//!
//! The command uses the same classifier as the language server's semantic
//! tokens, so a rendered page colors code exactly as the playground does.

use crate::error::CliError;
use compose_syntax::{Highlight, Source};
use std::io::{Read, Write};
use std::path::PathBuf;

#[derive(Debug, clap::Parser)]
pub(crate) struct Args {
    /// Source file to highlight; reads stdin when omitted or `-`.
    file: Option<PathBuf>,
    /// Output format.
    #[arg(long, value_enum, default_value_t = Format::Html)]
    format: Format,
}

/// How highlighted source is written.
#[derive(Clone, Copy, Debug, clap::ValueEnum)]
enum Format {
    /// A `<pre><code>` block whose tokens are `<span class="hl-...">` elements.
    Html,
    /// One JSON object per token with its byte range, tag, and declaration flag.
    Json,
}

/// Highlights one source and writes it to stdout.
pub(crate) fn run(args: &Args) -> Result<(), CliError> {
    let text = match args.file.as_deref() {
        Some(path) if path.as_os_str() != "-" => std::fs::read_to_string(path)?,
        _ => {
            let mut text = String::new();
            std::io::stdin().read_to_string(&mut text)?;
            text
        }
    };
    let source = Source::from_string("highlight.cmps", text.as_str());
    let highlights = compose_syntax::highlight(source.root_node());
    let output = match args.format {
        Format::Html => html(&text, &highlights),
        Format::Json => json(&highlights),
    };
    std::io::stdout().write_all(output.as_bytes())?;
    Ok(())
}

/// Renders `text` as HTML with one span per highlighted token.
fn html(text: &str, highlights: &[Highlight]) -> String {
    let mut out = String::from("<pre class=\"compose\"><code>");
    let mut at = 0;
    for highlight in highlights {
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

/// Renders highlights as a JSON array.
fn json(highlights: &[Highlight]) -> String {
    let tokens: Vec<_> = highlights
        .iter()
        .map(|highlight| {
            serde_json::json!({
                "start": highlight.range.start,
                "end": highlight.range.end,
                "tag": highlight.tag.name(),
                "declaration": highlight.declaration,
            })
        })
        .collect();
    format!("{}\n", serde_json::Value::Array(tokens))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn html_escapes_text_and_wraps_tokens() {
        let text = "fn f() { 1 < 2 }";
        let source = Source::from_string("t.cmps", text);
        let rendered = html(text, &compose_syntax::highlight(source.root_node()));
        assert_eq!(
            rendered,
            "<pre class=\"compose\"><code><span class=\"hl-keyword\">fn</span> \
             <span class=\"hl-function hl-declaration\">f</span>() { \
             <span class=\"hl-number\">1</span> <span class=\"hl-operator\">&lt;</span> \
             <span class=\"hl-number\">2</span> }</code></pre>\n"
        );
    }
}
