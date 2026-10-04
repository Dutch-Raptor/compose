#[cfg(test)]
use {
    crate::test::{Stage, analyse_code},
    compose_error_codes::E0011_UNBOUND_VARIABLE,
};

#[test]
fn is_expression() {
    let result = analyse_code(
        r#"
    let two_is_even = 2 is int x && x % 2 == 0;

    assert(two_is_even);
    "#,
        Stage::Check,
    );
    assert_eq!(result.reached, Stage::Check);
    assert!(
        result
            .errors()
            .iter()
            .any(|d| d.message.contains("unsupported expression"))
    );
}

#[test]
fn is_expression_flow_scope_does_not_leak() {
    analyse_code(
        r#"
        let two_is_even = 2 is int x && x % 2 == 0;

        x; // should not be in scope here
    "#,
        Stage::Resolve,
    )
    .assert_errors(&[&E0011_UNBOUND_VARIABLE]);
}
