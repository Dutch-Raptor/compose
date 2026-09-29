use {crate::test::assert_eval, compose_library::Value};

#[test]
fn fibonacci() {
    let input = r#"
        let mut a = 1;
        let mut b = 0;
        let mut i = 1;

        while (i < 92) {
            a += b;
            b = a - b;
            i += 1;
        };

        a;
    "#;

    assert_eq!(assert_eval(input), Value::Int(7540113804746346429));
}

#[test]
fn shared_state() {
    let input = r#"
        let mut i = box::new(0);
        
        let inc = { ref mut v => *v += 1; };
        
        inc(i);
        
        assert::eq(*i, 1);
        
        inc(i);
        
        assert::eq(*i, 2);
    "#;

    assert_eval(input);
}

#[test]
fn closure_recursion() {
    let input = r#"
        // Recursively clamps a value to <= 0;
        let no_pos = { v =>
            if (v > 0) {
                no_pos(v - 1);
            } else {
                v;
            };
        };

        assert::eq(no_pos(5), 0);
        assert::eq(no_pos(-2), -2);
    "#;

    assert_eval(input);
}

#[test]
fn closure_recursion_2() {
    let input = r#"
        let fact = { n  =>
            if (n == 0) {
                1;
            } else {
                n * fact(n - 1);
            };
        };
        
        assert::eq(fact(5), 120);
    "#;

    assert_eval(input);
}

#[test]
fn closure_capturing() {
    let input = r#"
        let create_counter = { from = 0 =>
            let mut cur = box::new(from);
            { |ref mut cur| =>
                let ret = *cur;
                *cur += 1;
                ret;
            };
        };

        let counter = create_counter(from: 3);

        assert::eq(counter(), 3);
        assert::eq(counter(), 4);
        assert::eq(counter(), 5);
        assert::eq(counter(), 6);
        assert::eq(counter(), 7);
        assert::eq(counter(), 8);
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
        assert::eq(xs.len(), 2);
        assert::eq(xs.is_empty(), false);
        assert::eq(while (false) { 5 }, ());
        assert::eq(while (true) { break; }, ());
        assert::eq(for (x in xs) { x }, ());
        assert::eq(for (x in []) { x }, ());
        let mut total = 0;
        for (x in xs) { for (y in xs) { total += y; break; }; };
        assert::eq(total, 2);
        let mut count = 0;
        for (x in xs) { count += 1; continue; count += 100; };
        assert::eq(count, 2);
        let first = { values => for (x in values) { return x; }; 0 };
        assert::eq(first(xs), 1);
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
        assert::eq(values.len(), 2);
    "#,
    );
}

#[test]
fn class_assignment_aliases_heap_identity_and_fields_mutate_in_place() {
    let value = assert_eval(
        r#"
        class Rect { h: Int, w: Int }
        let original = Rect { h: 2, w: 3 };
        let alias = original;
        alias.w = 7;
        assert::eq(original, alias);
        assert::eq(original.w, 7);
        original.w
    "#,
    );
    assert_eq!(value, Value::Int(7));
}

#[test]
fn inherent_class_methods_execute_with_self_and_associated_construction() {
    let value = assert_eval(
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
        assert::eq(rect.width(), 7);
        let width = Rect::width;
        width(rect)
    "#,
    );
    assert_eq!(value, Value::Int(7));
}
