//! Conversion between compiler byte offsets and LSP UTF-16 positions.
use lsp_types::{Position, Range};

/// Converts a UTF-8 byte offset into an LSP UTF-16 position.
pub(crate) fn position(text: &str, byte: usize) -> Option<Position> {
    let prefix = text.get(..byte)?;
    let line = u32::try_from(prefix.bytes().filter(|b| *b == b'\n').count()).ok()?;
    let start = prefix.rfind('\n').map_or(0, |i| i + 1);
    let character = u32::try_from(
        prefix[start..]
            .trim_end_matches('\r')
            .encode_utf16()
            .count(),
    )
    .ok()?;
    Some(Position::new(line, character))
}

/// Converts an LSP UTF-16 position into a UTF-8 byte offset.
pub(crate) fn offset(text: &str, position: Position) -> Option<usize> {
    let mut start = 0;
    for _ in 0..position.line {
        start += text.get(start..)?.find('\n')? + 1;
    }
    let line = text.get(start..)?.split('\n').next()?;
    let line = line.strip_suffix('\r').unwrap_or(line);
    let mut units = 0;
    for (byte, ch) in line.char_indices() {
        if units == position.character {
            return Some(start + byte);
        }
        units += u32::try_from(ch.len_utf16()).ok()?;
        if units > position.character {
            return None; // A position cannot split a surrogate pair.
        }
    }
    // LSP positions beyond the end of a line denote the end of that line.
    Some(start + line.len())
}

/// Converts a UTF-8 byte range into an LSP UTF-16 range.
pub(crate) fn range(text: &str, bytes: std::ops::Range<usize>) -> Option<Range> {
    if bytes.start > bytes.end {
        return None;
    }
    Some(Range::new(
        position(text, bytes.start)?,
        position(text, bytes.end)?,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn unicode_crlf_and_end_of_document() {
        let text = "a😀é\r\nnext\n";
        assert_eq!(position(text, 5), Some(Position::new(0, 3)));
        assert_eq!(offset(text, Position::new(0, 3)), Some(5));
        assert_eq!(offset(text, Position::new(0, 2)), None);
        assert_eq!(offset(text, Position::new(0, 999)), Some(7));
        assert_eq!(offset(text, Position::new(1, 0)), Some(9));
        assert_eq!(offset(text, Position::new(2, 0)), Some(text.len()));
        assert_eq!(offset(text, Position::new(3, 0)), None);
        assert_eq!(position(text, 2), None);
    }
}
