use compose_syntax::Source;

#[test]
fn unsupported_map_assignment_is_lossless_and_reports_an_error_instead_of_panicking() {
    let text = "{value}=source; let next = 1;";
    let source = Source::from_string("unsupported", text);
    assert_eq!(source.root_node().to_text(), text);
    assert!(
        source
            .root_node()
            .errors()
            .iter()
            .any(|error| error.message == "map destructuring assignment is not supported")
    );
    assert!(
        source
            .root_node()
            .children()
            .any(|node| node.kind() == compose_syntax::SyntaxKind::LetBinding)
    );
}
