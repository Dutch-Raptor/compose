use {
    crate::test::{assert_eval, assert_eval_value},
    compose_library::Value,
};

#[test]
fn fibonacci() {
    let input = r#"
        let mut a = 1;
        let mut b = 0;
        let mut i = 1;

        while (i != 92) {
            a += b;
            b = a - b;
            i += 1;
        };

        a
    "#;

    assert_eq!(
        assert_eval_value(input, "Int"),
        Value::Int(7540113804746346429)
    );
}

#[test]
fn shared_state() {
    let input = r#"
        class Counter { value: Int }
        let counter = Counter { value: 0 };
        let inc = { => counter.value += 1; };
        inc(); assert(counter.value == 1);
        inc(); assert(counter.value == 2);
    "#;

    assert_eval(input);
}

#[test]
fn closure_recursion() {
    let input = r#"
        // Recursively clamps a value to <= 0;
        fn no_pos(v: Int) -> Int {
            if (v != 0) {
                no_pos(v - 1)
            } else {
                v
            }
        };

        assert((no_pos(5)) == (0));
        assert((no_pos(0)) == (0));
    "#;

    assert_eval(input);
}

#[test]
fn closure_recursion_2() {
    let input = r#"
        fn fact(n: Int) -> Int {
            if (n == 0) {
                1
            } else {
                n * fact(n - 1)
            }
        };
        
        assert((fact(5)) == (120));
    "#;

    assert_eval(input);
}

#[test]
fn closure_capturing() {
    let input = r#"
        class Counter { value: Int }
        let create_counter = { from: Int = 0 =>
            let cur = Counter { value: from };
            { => let ret = cur.value; cur.value += 1; ret }
        };

        let counter = create_counter(from: 3);

        assert((counter()) == (3));
        assert((counter()) == (4));
        assert((counter()) == (5));
        assert((counter()) == (6));
        assert((counter()) == (7));
        assert((counter()) == (8));
    "#;

    assert_eval(input);
}

#[test]
fn vector_constructor_and_unit_loop_results() {
    assert_eval(
        r#"
        let mut xs = Vec::new();
        xs.push(1);
        xs.push(2);
        assert((xs.len()) == (2));
        assert((xs.is_empty()) == (false));
        assert((while (false) { 5 }) == (()));
        assert((while (true) { break; }) == (()));
        assert((for (x in xs) { x }) == (()));
        let empty: Vec<Int> = [];
        assert((for (x in empty) { x }) == (()));
        let mut total = 0;
        for (x in xs) { for (y in xs) { total += y; break; }; };
        assert((total) == (2));
        let mut count = 0;
        for (x in xs) { count += 1; continue; };
        assert((count) == (2));
        let first = { values => for (x in values) { return x; }; 0 };
        assert((first(xs)) == (1));
    "#,
    );
}

#[test]
fn mutating_native_methods_do_not_require_mutable_bindings() {
    assert_eval(
        r#"
        let values = Vec::new();
        values.push(1);
        values.push(2);
        assert((values.len()) == (2));
    "#,
    );
}

#[test]
fn class_assignment_aliases_heap_identity_and_fields_mutate_in_place() {
    let value = assert_eval_value(
        r#"
        class Rect { h: Int, w: Int }
        let original = Rect { h: 2, w: 3 };
        let alias = original;
        alias.w = 7;
        assert(original.w == alias.w);
        assert((original.w) == (7));
        original.w
    "#,
        "Int",
    );
    assert_eq!(value, Value::Int(7));
}

#[test]
fn inherent_class_methods_execute_with_self_and_associated_construction() {
    let value = assert_eval_value(
        r#"
        class Rect { h: Int, w: Int }
        impl Rect {
            pub fn new(h: Int, w: Int) -> Self { Self { h, w } }
            pub fn width(self) -> Int { self.w }
            pub fn resize(mut self, width: Int) -> Self {
                self.w = width;
                self
            }
        }
        let rect = Rect::new(2, 3).resize(7);
        assert((rect.width()) == (7));
        let width = Rect::width;
        width(rect)
    "#,
        "Int",
    );
    assert_eq!(value, Value::Int(7));
}
