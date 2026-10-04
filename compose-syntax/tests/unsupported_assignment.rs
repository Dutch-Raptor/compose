use compose_syntax::{FileId, SyntaxKind, parse_body};
#[test]
fn unsupported_map_assignment_is_lossless_and_reports_an_error_instead_of_panicking() {
    let text = "{value: 1}=source; let next = 1;";
    let source = parse_body(text, FileId::fake("unsupported"));
    assert_eq!(source.to_text(), text);
    assert!(!source.errors().is_empty());
    assert!(
        source
            .children()
            .any(|node| node.kind() == SyntaxKind::LetBinding)
    );
}
