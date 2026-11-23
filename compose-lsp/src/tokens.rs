//! Semantic tokens from the compiler's highlighting classifier.

use compose_syntax::{Highlight, Tag};
use lsp_types::{
    SemanticToken, SemanticTokenModifier, SemanticTokenType, SemanticTokens, SemanticTokensLegend,
};

/// Token types in legend order; [`token_type`] indexes into this list.
const TYPES: [SemanticTokenType; 15] = [
    SemanticTokenType::KEYWORD,
    SemanticTokenType::COMMENT,
    SemanticTokenType::STRING,
    SemanticTokenType::NUMBER,
    SemanticTokenType::OPERATOR,
    SemanticTokenType::NAMESPACE,
    SemanticTokenType::CLASS,
    SemanticTokenType::INTERFACE,
    SemanticTokenType::TYPE,
    SemanticTokenType::TYPE_PARAMETER,
    SemanticTokenType::FUNCTION,
    SemanticTokenType::METHOD,
    SemanticTokenType::PARAMETER,
    SemanticTokenType::VARIABLE,
    SemanticTokenType::PROPERTY,
];

/// Bit for [`SemanticTokenModifier::DECLARATION`] in the legend.
const DECLARATION: u32 = 1 << 0;
/// Bit for [`SemanticTokenModifier::DOCUMENTATION`] in the legend.
const DOCUMENTATION: u32 = 1 << 1;

/// Returns the legend the server advertises during `initialize`.
pub(crate) fn legend() -> SemanticTokensLegend {
    SemanticTokensLegend {
        token_types: TYPES.to_vec(),
        token_modifiers: vec![
            SemanticTokenModifier::DECLARATION,
            SemanticTokenModifier::DOCUMENTATION,
        ],
    }
}

/// Returns the legend index of the token type that presents `tag`.
const fn token_type(tag: Tag) -> u32 {
    match tag {
        Tag::Keyword => 0,
        Tag::Comment | Tag::DocComment => 1,
        Tag::String => 2,
        Tag::Number => 3,
        Tag::Operator => 4,
        Tag::Namespace => 5,
        Tag::Class => 6,
        Tag::Interface => 7,
        Tag::Type => 8,
        Tag::TypeParameter => 9,
        Tag::Function => 10,
        Tag::Method => 11,
        Tag::Parameter => 12,
        Tag::Variable => 13,
        Tag::Property => 14,
    }
}

/// Encodes ordered highlights of `text` as relative LSP semantic tokens.
///
/// Tokens are measured in UTF-16 code units. A highlight that spans lines, such
/// as a block comment, is split into one token per line, because clients need
/// not support multi-line tokens.
pub(crate) fn encode(text: &str, highlights: &[Highlight]) -> SemanticTokens {
    let lines = LineIndex::new(text);
    let mut data = Vec::with_capacity(highlights.len());
    let mut previous = (0, 0);
    for highlight in highlights {
        let modifiers = if highlight.declaration {
            DECLARATION
        } else {
            0
        } | if highlight.tag == Tag::DocComment {
            DOCUMENTATION
        } else {
            0
        };
        for (line, start, length) in lines.pieces(text, highlight.range.clone()) {
            if length == 0 {
                continue;
            }
            let delta_line = line - previous.0;
            let delta_start = if delta_line == 0 {
                start - previous.1
            } else {
                start
            };
            data.push(SemanticToken {
                delta_line,
                delta_start,
                length,
                token_type: token_type(highlight.tag),
                token_modifiers_bitset: modifiers,
            });
            previous = (line, start);
        }
    }
    SemanticTokens {
        result_id: None,
        data,
    }
}

/// Byte offsets at which each line of a text starts.
struct LineIndex {
    /// Start offset of every line, beginning with 0.
    starts: Vec<usize>,
}

impl LineIndex {
    /// Indexes the line starts of `text`.
    fn new(text: &str) -> Self {
        let starts = std::iter::once(0)
            .chain(text.match_indices('\n').map(|(at, _)| at + 1))
            .collect();
        Self { starts }
    }

    /// Splits a byte range into `(line, utf16 column, utf16 length)` pieces,
    /// one per line it touches, excluding line terminators.
    fn pieces<'a>(
        &'a self,
        text: &'a str,
        range: std::ops::Range<usize>,
    ) -> impl Iterator<Item = (u32, u32, u32)> + 'a {
        let first = self.starts.partition_point(|start| *start <= range.start) - 1;
        (first..self.starts.len())
            .take_while(move |line| self.starts[*line] < range.end.max(range.start + 1))
            .map(move |line| {
                let line_start = self.starts[line];
                let line_end = self
                    .starts
                    .get(line + 1)
                    .map_or(text.len(), |next| next - 1);
                let from = range.start.max(line_start);
                let to = range.end.min(line_end);
                let content = text[from..to.max(from)].trim_end_matches('\r');
                let column = utf16(&text[line_start..from]);
                (to_u32(line), column, utf16(content))
            })
    }
}

/// Counts the UTF-16 code units of `text`.
fn utf16(text: &str) -> u32 {
    to_u32(text.encode_utf16().count())
}

/// Narrows a count to the protocol's `u32`, saturating on absurdly large files.
fn to_u32(count: usize) -> u32 {
    u32::try_from(count).unwrap_or(u32::MAX)
}

#[cfg(test)]
mod tests {
    use super::*;
    use compose_syntax::Source;

    fn tokens(text: &str) -> Vec<SemanticToken> {
        let source = Source::from_string("tokens.cmps", text);
        encode(text, &compose_syntax::highlight(source.root_node())).data
    }

    #[test]
    fn tokens_are_relative_and_utf16() {
        let data = tokens("let é = 1;\nlet b = \"😀\" ;");
        let absolute: Vec<_> = data
            .iter()
            .scan((0, 0), |at, token| {
                if token.delta_line > 0 {
                    *at = (at.0 + token.delta_line, token.delta_start);
                } else {
                    at.1 += token.delta_start;
                }
                Some((at.0, at.1, token.length, token.token_type))
            })
            .collect();
        assert_eq!(
            absolute,
            vec![
                (0, 0, 3, 0),  // let
                (0, 4, 1, 13), // é
                (0, 6, 1, 4),  // =
                (0, 8, 1, 3),  // 1
                (1, 0, 3, 0),  // let
                (1, 4, 1, 13), // b
                (1, 6, 1, 4),  // =
                (1, 8, 4, 2),  // "😀" is four UTF-16 units
            ]
        );
        let declared = tokens("fn f() {}");
        assert_eq!(
            (declared[1].token_type, declared[1].token_modifiers_bitset),
            (10, DECLARATION)
        );
    }

    #[test]
    fn multi_line_comments_split_per_line() {
        let data = tokens("/* one\r\ntwo */ let x = 1;");
        assert_eq!(data[0].length, 6);
        assert_eq!(
            (data[1].delta_line, data[1].delta_start, data[1].length),
            (1, 0, 6)
        );
    }
}
