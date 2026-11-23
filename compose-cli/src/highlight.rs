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
    let output = match args.format {
        Format::Html => compose_doc::highlight_html(&text),
        Format::Json => {
            let source = Source::from_string("highlight.cmps", text.as_str());
            json(&compose_syntax::highlight(source.root_node()))
        }
    };
    std::io::stdout().write_all(output.as_bytes())?;
    Ok(())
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
