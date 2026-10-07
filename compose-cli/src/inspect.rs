//! Human-readable syntax inspection shared by static CLI commands.

use compose_syntax::{FileId, Lexer, SyntaxKind};

/// Prints every non-terminal lexer token for `input` using authored file spans.
pub(crate) fn print_tokens(input: &str, file_id: FileId) {
    let mut lexer = Lexer::new(input, file_id);
    let mut tokens = Vec::new();
    loop {
        match lexer.next() {
            (SyntaxKind::End, _) => break,
            (_, node) => tokens.push(node),
        }
    }

    println!("Tokens: {tokens:#?}\n");
}
