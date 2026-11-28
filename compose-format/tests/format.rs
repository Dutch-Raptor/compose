#![allow(clippy::panic, clippy::literal_string_with_formatting_args)] // Fixture syntax and contextual test failures.
use compose_format::{Options, format};

// Format snippets in their real syntactic function context. The production
// formatter continues to require a complete module.
fn formatted(text: &str, width: usize) -> String {
    let options = Options {
        max_width: width + 4,
    };
    let source = format!("fn __fixture() {{\n{text}\n}}");
    let output =
        format(&source, options).unwrap_or_else(|error| panic!("{error}\nInput:\n{source}"));
    assert_eq!(
        format(&output, options).expect("the formatter's output must remain valid"),
        output,
        "not idempotent"
    );
    let body = output
        .strip_prefix("fn __fixture() {\n")
        .expect("the formatter must retain the fixture function");
    let end = body
        .rfind('}')
        .expect("the formatter must retain the fixture closing brace");
    let body = &body[..end];
    let mut result = body
        .lines()
        .map(|line| line.strip_prefix("    ").unwrap_or(line))
        .collect::<Vec<_>>()
        .join("\n");
    result.push('\n');
    if text.starts_with("// fmt: off") && !text.contains("// fmt: on")
        || text.ends_with("// fmt: on")
    {
        while result.ends_with(['\n', '\r']) {
            result.pop();
        }
    }
    if text
        .find('\n')
        .is_some_and(|i| i > 0 && text.as_bytes()[i - 1] == b'\r')
    {
        result = result.replace('\n', "\r\n");
    }
    result
}

#[test]
fn standard_layouts() {
    assert_eq!(
        formatted(
            "class Label{text:String}\nfn identity(value:Int)->Int{value}\nlet increment={value=>value+1};\nlet label=Label{text:\"hello\"};",
            100
        ),
        "class Label {\n    text: String,\n}\nfn identity(value: Int) -> Int {\n    value\n}\nlet increment = { value => value + 1 };\nlet label = Label { text: \"hello\" };\n"
    );
    assert_eq!(
        formatted("let increment={value=>println(value);value+1};", 100),
        "let increment = { value =>\n    println(value);\n    value + 1\n};\n"
    );
    assert_eq!(
        formatted(
            "fn convert<T,U>(value:T)->U where T:Into<U>{value.into()}",
            100
        ),
        "fn convert<T, U>(value: T) -> U\nwhere\n    T: Into<U>,\n{\n    value.into()\n}\n"
    );
    assert_eq!(
        formatted(
            "extension<T> FirstOr for Vec<T> where T:Display{fn first_or(self,value:T)->T{value}}",
            100
        ),
        "extension<T> FirstOr for Vec<T>\nwhere\n    T: Display, {\n    fn first_or(self, value: T) -> T {\n        value\n    }\n}\n"
    );
}

#[test]
fn wrapping_and_trailing_commas() {
    assert_eq!(
        formatted("emit(first_value,second_value,suffix:\"done\");", 30),
        "emit(\n    first_value,\n    second_value,\n    suffix: \"done\",\n);\n"
    );
    let result = formatted("let result = source.transform().collect();", 30);
    assert!(result.contains("\n    .transform()"), "{result}");
    let result = formatted("let answer = first_long_value + second_long_value;", 30);
    assert!(result.contains("\n    + second_long_value"), "{result}");
    let result = formatted("let result = source.first().second().third();", 30);
    assert_eq!(
        result,
        "let result = source\n    .first()\n    .second()\n    .third();\n"
    );
    let result = formatted("let answer = first_value + second_value + third_value;", 30);
    assert_eq!(
        result,
        "let answer = first_value\n    + second_value\n    + third_value;\n"
    );
}

#[test]
fn comments_in_lists_and_trailing_lambdas() {
    for source in [
        "fn main(){call(first, // first argument\n second);}",
        "fn main(){let values=[1, // first\n2, // last\n];}",
        "/// class\nclass C {\n/// field\nx:Int, // note\ny:Int\n}",
        "foo {value=>value+1}; foo(1) {value=>value+1};",
        "let values = Pair { // start\n a: 1, b: 2 // end\n };",
        "fn main(){ // body note\ncall(a, // a note\nb // b note\n);}",
        "let f={x=> // body note\nx+1};",
        "fn f<T>(value:T)->T where T:Display, // bound note\n{value}",
    ] {
        formatted(source, 40);
    }
    assert_eq!(
        formatted("foo {value=>value+1};", 100),
        "foo { value => value + 1 };\n"
    );
    assert_eq!(
        formatted("foo(1) {value=>value+1};", 100),
        "foo(1) { value => value + 1 };\n"
    );
    assert_eq!(formatted("let f={=>1};", 100), "let f = { => 1 };\n");
    assert_eq!(formatted("use root::{b,a};", 100), "use root::{b, a};\n");
    assert_eq!(
        formatted("call(a, // a note\nb // b note\n);", 100),
        "call(\n    a, // a note\n    b, // b note\n);\n"
    );
}

#[test]
fn directives_only_apply_to_standalone_comment_tokens() {
    assert!(formatted("let x=\"// fmt: on\"; // fmt: on\nlet y=2;", 100).contains("let y = 2;"));
    assert_eq!(
        formatted("// fmt: off\n// fmt: off\nlet x=1;\n// fmt: on", 100),
        "// fmt: off\n// fmt: off\nlet x=1;\n// fmt: on"
    );
}

#[test]
fn literals_comments_documentation_and_newline_sensitive_syntax() {
    let result = formatted(
        "/// docs\nfn café()->String{\n// note\n\"first\n  second\"\n}\n\n\nlet x=1; // trailing\nlet y=-2;",
        100,
    );
    assert!(result.contains("\"first\n  second\""));
    assert!(result.contains("/// docs\nfn café()"));
    assert!(result.contains("    // note\n"));
    assert!(
        result.contains("let x = 1; // trailing\nlet y = -2;"),
        "{result}"
    );
    formatted("fn main(){ Name;\n{ println(1); } }", 100);
    assert_eq!(formatted("// last comment   ", 100), "// last comment   \n");
    assert_eq!(
        formatted("// windows comment   \r\nlet x=1;\r\n", 100),
        "// windows comment   \r\nlet x = 1;\r\n"
    );
}

#[test]
fn syntax_families_without_typechecking() {
    for source in [
        "pub mod child {pub fn f()->Int{1}} use child::{f as renamed};",
        "interface I<T> {concrete fn f(self, ...values: T, suffix: String = \"!\") -> T;} impl I<Int> for C {concrete fn f(self, ...values: Int, suffix: String = \"!\") -> Int {values[0]}}",
        "fn f(callback:fn(Int, ...Int, suffix?: String)->!){} class Pair<L,R>{left:L,right:R} let pair=Pair{left:1,right:true};",
        "let [first,..rest]=[1,2,3]; let x=Pair{a:1,b:2};",
        "fn main(){let mut x=0;while(x<10){x+=1;continue;};for(value in 0..=10){if(value==3){break;};};return;}",
        "let x=match([1,2,3]){[]=>\"empty\",[_,_,..rest] if condition=>7,3|4|5=>8,};",
        "let x = <C as I<Int>>::f; let y = value is Int; let z = !(x == y) && true || false;",
        "let x = {value: Int, suffix: String = \"!\" => println(value, suffix); value};",
    ] {
        for width in [20, 100] {
            formatted(source, width);
        }
    }
}

#[test]
fn nested_disabled_regions_and_construct_fallback() {
    let source = "let x=1;\n// fmt: off\nlet  untouched= 2;  \n// fmt: off\nlet inner=3;\n// fmt: on\n// fmt: on\nlet y=4;";
    let output = formatted(source, 100);
    assert!(output.starts_with("let x = 1;\n"));
    assert!(output.contains("let  untouched= 2;  \n"));
    assert!(output.ends_with("let y = 4;\n"));
    let source = "fn main(){\n    call(\n// fmt: off\n         1,2,\n// fmt: on\n3);\n}\nlet y=4;";
    let result = formatted(source, 100);
    assert!(result.starts_with("fn main() {\n"));
    assert!(
        result.contains("call(\n// fmt: off\n     1,2,\n// fmt: on\n3);\n"),
        "{result}"
    );
    assert!(result.ends_with("let y = 4;\n"));
    assert_eq!(
        formatted("// fmt: off\nlet  x=1;  ", 100),
        "// fmt: off\nlet  x=1;  "
    );
    let source = "fn main(){\nlet before=1;\n// fmt: off\nlet  untouched=2;  \n// fmt: off\nlet inner=3;\n// fmt: on\n// fmt: on\nlet after=4;\n}";
    assert_eq!(
        formatted(source, 100),
        "fn main() {\n    let before = 1;\n// fmt: off\nlet  untouched=2;  \n// fmt: off\nlet inner=3;\n// fmt: on\n// fmt: on\n    let after = 4;\n}\n"
    );
}

#[test]
fn liberal_shapes_format_as_written() {
    // Validation rejects these forms, but they parse without syntax errors (ADR 0037).
    assert_eq!(
        formatted(
            "pub fn helper()->Int{1}
pub let x=helper();
let r=f(1,b=2);",
            100
        ),
        "pub fn helper() -> Int {
    1
}
pub let x = helper();
let r = f(1, b = 2);
"
    );
}

#[test]
fn invalid_input_is_rejected() {
    for text in [
        "fn broken( {",
        "// fmt: on\nlet x=1;",
        "// fmt: off\nfn broken( {",
        "{value}=source;",
    ] {
        assert!(format(text, Options::default()).is_err(), "{text}");
    }
}

#[test]
fn newline_convention_preserves_literal_interiors() {
    assert_eq!(
        formatted("let x=1;\r\nlet y=2;\n", 100),
        "let x = 1;\r\nlet y = 2;\r\n"
    );
    let result = formatted("let x=\"one\n two\";\r\n", 100);
    assert_eq!(result, "let x = \"one\n two\";\n");
}

#[test]
fn every_valid_example_preserves_syntax_and_is_idempotent() {
    fn visit(path: &std::path::Path, count: &mut usize) {
        for entry in std::fs::read_dir(path).expect("examples") {
            let path = entry.expect("entry").path();
            if path.is_dir() {
                visit(&path, count);
            } else if path.extension().is_some_and(|e| e == "cmps") {
                let text = std::fs::read_to_string(&path).expect("source");
                let source = compose_syntax::Source::from_string("example", text.clone());
                if source.root_node().errors().is_empty() {
                    for width in [40, 100] {
                        let output = format(&text, Options { max_width: width })
                            .unwrap_or_else(|e| panic!("{} at width {width}: {e}", path.display()));
                        assert_eq!(
                            format(&output, Options { max_width: width }).expect("second pass"),
                            output,
                            "{} at width {width}",
                            path.display()
                        );
                    }
                    *count += 1;
                }
            }
        }
    }
    let mut count = 0;
    visit(
        &std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../examples"),
        &mut count,
    );
    assert!(count >= 30, "expected broad syntax coverage, got {count}");
}
