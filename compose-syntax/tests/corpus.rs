//! Invariants that the parser keeps on every input, checked over a corpus.
//!
//! The corpus is every example program, a set of broken programs (probes), and token-level
//! mutations of both. For each input the parser must not panic, and its tree must read back
//! as the input. Locality, the share of top-level items that an edit elsewhere leaves
//! unchanged, is measured rather than required.
//!
//! The results are compared with `tests/corpus/baseline.txt`, which also lists every known
//! violation, so a change that fixes one removes its line and a change that adds one fails.
//! After a change meant to move the numbers, regenerate the file with
//! `UPDATE_CORPUS_BASELINE=1 cargo test -p compose-syntax --test corpus` and review its diff.

use std::collections::HashSet;
use std::fmt::Write as _;
use std::ops::Range;
use std::panic::{self, AssertUnwindSafe};
use std::path::{Path, PathBuf};

use compose_syntax::{FileId, Lexer, SyntaxKind, SyntaxNode, parse, parse_body};

/// Broken programs whose recovery the parser milestones track, parsed as function bodies.
const PROBES: &[(&str, &str)] = &[
    (
        "missing-rhs-then-let",
        "let x = 1 +\nlet y = 2;\nlet z = 3;",
    ),
    ("missing-rhs-typed-use", "let x = 1 +\nlet y: Str = x;"),
    (
        "unclosed-string",
        "let s = \"hello;\nlet y = 2;\nlet z = 3;",
    ),
    (
        "unclosed-array-before-let",
        "let a = [1, 2\nlet y = 2;\nlet z = 3;",
    ),
    ("unclosed-call", "foo(1, 2\nlet y = 2;"),
    ("unclosed-call-semicolon", "foo(1, 2;\nlet y = 2;"),
    (
        "unclosed-call-typed",
        "let s: Int = foo(1, 2;\nlet t = s + 1;",
    ),
    ("stray-close", "let x = (1 + 2));\nlet y = 2;"),
    ("empty-argument", "foo(1, , 3);\nlet y = 2;"),
    ("unclosed-index", "xs[1 +\nlet y = 2;"),
    (
        "lambda-missing-default",
        "let f = { a = , b => a + b };\nlet y = 2;",
    ),
    (
        "lambda-missing-rhs",
        "let f = { a, b => a + };\nlet r: Int = f(1, 2);",
    ),
    (
        "block-closed-by-paren",
        "foo({ let a = 1 + ), 2);\nlet y = 2;",
    ),
    ("missing-separator", "(1 2);\nlet y = 2;"),
    (
        "missing-initializer",
        "let x = ;\nlet y = x + 1;\nlet z: Str = y;",
    ),
    ("missing-initializer-alone", "let x = ;"),
    ("missing-operand", "let n: Int = -;"),
    ("unclosed-paren", "let n: Int = (;\nlet m = n + 1;"),
    ("unclosed-index-after-array", "let n: Int = [1, 2][;"),
    ("lambda-parenthesized-parameter", "{ (a) => a }"),
    ("match-parenthesized-pattern", "match (x) { (a) => 1 }"),
    ("destructuring-parenthesized-item", "let [(a)] = b"),
];

/// Broken modules whose delimiter recovery the parser milestones track.
///
/// Each one breaks a delimiter inside `f` and is followed by `fn g`, which should stay
/// its own item.
const MODULE_PROBES: &[(&str, &str)] = &[
    (
        "inner-brace-missing",
        "fn f() {\n    if (x) {\n        a();\n        b();\n}\nfn g() {}\n",
    ),
    ("condition-without-paren", "fn f() { if x } fn g() { 1 }\n"),
    (
        "block-closed-by-paren-in-item",
        "fn f() {\n    foo({ let a = 1 + ), 2);\n}\nfn g() {}\n",
    ),
    (
        "bracket-for-brace",
        "fn f() {\n    if (a) { b ]\n}\nfn g() {}\n",
    ),
    (
        "paren-for-pipe",
        "fn f() {\n    { |a, b) c }\n}\nfn g() {}\n",
    ),
    (
        "function-brace-missing",
        "fn f() {\n    a();\n\nfn g() {}\n",
    ),
];

/// Tokens inserted by the insertion mutation, chosen by position so each is exercised.
const INSERTED: &[&str] = &[
    "(", ")", "{", "}", "[", "]", ",", ";", "let", "=", "+", "|", "fn", ".", ":", "=>",
];

/// Largest number of mutations of one kind applied to one source.
///
/// Positions are spread evenly over the source when it has more candidates than this.
const MUTATIONS_PER_KIND: usize = 64;

/// Which entry point parses an input.
#[derive(Clone, Copy)]
enum Grammar {
    /// Module source, as files are parsed.
    Module,
    /// Function-body contents, which may contain statements.
    Body,
}

impl Grammar {
    /// Parses `text` with this entry point.
    fn parse(self, text: &str) -> SyntaxNode {
        let file = FileId::fake("corpus.cmps");
        match self {
            Self::Module => parse(text, file),
            Self::Body => parse_body(text, file),
        }
    }
}

/// One unmutated source in the corpus.
struct Source {
    /// Stable name used in the baseline.
    name: String,
    text: String,
    grammar: Grammar,
}

/// A mutated copy of a source and the byte range of the source that the edit replaced.
struct Mutation {
    name: String,
    text: String,
    edit: Range<usize>,
}

/// A top-level item: a non-trivia child of the root.
#[derive(PartialEq, Eq, Hash)]
struct Item {
    start: usize,
    kind: SyntaxKind,
    text: String,
}

/// What the corpus run observed, rendered into the baseline.
#[derive(Default)]
struct Report {
    inputs: usize,
    kept_items: usize,
    untouched_items: usize,
    source_errors: Vec<(String, usize)>,
    panics: Vec<(String, String)>,
    lossy: Vec<String>,
}

#[test]
fn corpus_matches_the_recorded_baseline() {
    let report = run(&corpus());
    let actual = report.render();

    let path = baseline_path();
    if std::env::var_os("UPDATE_CORPUS_BASELINE").is_some() {
        std::fs::write(&path, &actual).expect("the baseline is writable");
        return;
    }

    let expected = std::fs::read_to_string(&path)
        .unwrap_or_default()
        .replace("\r\n", "\n");
    if actual != expected {
        panic!("{}", mismatch(&expected, &actual, &report));
    }
}

/// Returns every example program, then every body probe and module probe, in a stable order.
fn corpus() -> Vec<Source> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let mut files = Vec::new();
    collect_programs(&root.join("examples"), &mut files);
    files.sort();

    let examples = files.into_iter().map(|path| Source {
        name: path
            .strip_prefix(&root)
            .expect("examples are under the workspace root")
            .to_string_lossy()
            .replace('\\', "/"),
        text: std::fs::read_to_string(&path)
            .expect("examples are readable")
            .replace("\r\n", "\n"),
        grammar: Grammar::Module,
    });
    let probes = PROBES.iter().map(|(name, text)| Source {
        name: format!("probe/{name}"),
        text: (*text).to_owned(),
        grammar: Grammar::Body,
    });
    let module_probes = MODULE_PROBES.iter().map(|(name, text)| Source {
        name: format!("probe/{name}"),
        text: (*text).to_owned(),
        grammar: Grammar::Module,
    });
    examples.chain(probes).chain(module_probes).collect()
}

/// Appends every Compose program under `dir` to `files`.
fn collect_programs(dir: &Path, files: &mut Vec<PathBuf>) {
    for entry in std::fs::read_dir(dir).expect("the examples directory is readable") {
        let path = entry.expect("directory entries are readable").path();
        if path.is_dir() {
            collect_programs(&path, files);
        } else if path
            .extension()
            .is_some_and(|extension| extension == "cmps")
        {
            files.push(path);
        }
    }
}

fn baseline_path() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/corpus/baseline.txt")
}

/// Parses every source and its mutations and records what the invariants observed.
fn run(sources: &[Source]) -> Report {
    // Panics are collected into the report instead of printed for each input.
    let hook = panic::take_hook();
    panic::set_hook(Box::new(|_| {}));

    let mut report = Report::default();
    for source in sources {
        let original = check(&mut report, &source.name, &source.text, source.grammar);
        let Some(original) = original else { continue };
        report
            .source_errors
            .push((source.name.clone(), original.errors().len()));

        let items = items(&original);
        for mutation in mutations(source) {
            if let Some(mutated) =
                check(&mut report, &mutation.name, &mutation.text, source.grammar)
            {
                report.measure_locality(&items, &mutation, &mutated, source.text.len());
            }
        }
    }

    panic::set_hook(hook);
    report
}

/// Parses one input, records panics and lossy trees, and returns the tree if there is one.
fn check(report: &mut Report, name: &str, text: &str, grammar: Grammar) -> Option<SyntaxNode> {
    report.inputs += 1;
    match panic::catch_unwind(AssertUnwindSafe(|| grammar.parse(text))) {
        Ok(tree) => {
            if tree.to_text() != text {
                report.lossy.push(name.to_owned());
            }
            Some(tree)
        }
        Err(payload) => {
            let message = payload
                .downcast_ref::<String>()
                .map(String::as_str)
                .or_else(|| payload.downcast_ref::<&str>().copied())
                .unwrap_or("non-string panic payload");
            report.panics.push((name.to_owned(), message.to_owned()));
            None
        }
    }
}

/// Returns the top-level items of `tree` with their byte offsets.
fn items(tree: &SyntaxNode) -> Vec<Item> {
    let mut start = 0;
    let mut items = Vec::new();
    for child in tree.children() {
        let text = child.to_text().to_string();
        let len = text.len();
        if !child.kind().is_trivia() {
            items.push(Item {
                start,
                kind: child.kind(),
                text,
            });
        }
        start += len;
    }
    items
}

impl Report {
    /// Counts the original items that the edit does not overlap and those the mutated tree
    /// still contains, unchanged, at their shifted offset.
    fn measure_locality(
        &mut self,
        original: &[Item],
        mutation: &Mutation,
        mutated: &SyntaxNode,
        original_len: usize,
    ) {
        let Range { start, end } = mutation.edit;
        let delta = mutation.text.len() as isize - original_len as isize;
        let mutated = items(mutated).into_iter().collect::<HashSet<_>>();

        for item in original {
            let item_end = item.start + item.text.len();
            // An insertion at an item's first token changes that item.
            let after = item.start > end || (item.start == end && end > start);
            let before = item_end <= start;
            if !before && !after {
                continue;
            }

            self.untouched_items += 1;
            let shifted = Item {
                start: if before {
                    item.start
                } else {
                    item.start
                        .checked_add_signed(delta)
                        .expect("offsets stay in range")
                },
                kind: item.kind,
                text: item.text.clone(),
            };
            if mutated.contains(&shifted) {
                self.kept_items += 1;
            }
        }
    }

    /// Renders the report in the baseline's format.
    fn render(&self) -> String {
        let mut out = String::from(
            "# Parser corpus baseline, compared by compose-syntax/tests/corpus.rs.\n\
             # Regenerate with UPDATE_CORPUS_BASELINE=1 and review the diff.\n",
        );
        writeln!(out, "inputs {}", self.inputs).unwrap();
        let share = if self.untouched_items == 0 {
            0.0
        } else {
            self.kept_items as f64 * 100.0 / self.untouched_items as f64
        };
        writeln!(
            out,
            "locality {} of {} untouched top-level items kept ({share:.1}%)",
            self.kept_items, self.untouched_items,
        )
        .unwrap();
        for (name, errors) in &self.source_errors {
            writeln!(out, "errors {name} {errors}").unwrap();
        }
        for (name, _) in &self.panics {
            writeln!(out, "panic {name}").unwrap();
        }
        for name in &self.lossy {
            writeln!(out, "lossy {name}").unwrap();
        }
        out
    }
}

/// Describes how the run differs from the baseline, with the panic messages behind new
/// panics.
fn mismatch(expected: &str, actual: &str, report: &Report) -> String {
    let expected_lines = expected.lines().collect::<HashSet<_>>();
    let actual_lines = actual.lines().collect::<HashSet<_>>();
    let mut out = String::from(
        "the corpus no longer matches tests/corpus/baseline.txt; if the change is intended, \
         regenerate it with UPDATE_CORPUS_BASELINE=1\n",
    );
    for line in expected.lines().filter(|line| !actual_lines.contains(line)) {
        writeln!(out, "- {line}").unwrap();
    }
    for line in actual.lines().filter(|line| !expected_lines.contains(line)) {
        writeln!(out, "+ {line}").unwrap();
        if let Some(name) = line.strip_prefix("panic ")
            && let Some((_, message)) = report.panics.iter().find(|(panicked, _)| panicked == name)
        {
            writeln!(out, "    {message}").unwrap();
        }
    }
    out
}

/// Returns the byte ranges of the significant tokens of `text`.
fn tokens(text: &str) -> Vec<Range<usize>> {
    let mut lexer = Lexer::new(text, FileId::fake("corpus.cmps"));
    let mut start = 0;
    let mut tokens = Vec::new();
    loop {
        let (kind, node) = lexer.next();
        if kind == SyntaxKind::End {
            break;
        }
        let end = start + node.text().len();
        if !kind.is_trivia() {
            tokens.push(start..end);
        }
        start = end;
    }
    tokens
}

/// Returns at most [`MUTATIONS_PER_KIND`] indices below `count`, spread evenly.
fn sample(count: usize) -> impl Iterator<Item = usize> {
    let step = count.div_ceil(MUTATIONS_PER_KIND).max(1);
    (0..count).step_by(step)
}

/// Returns the token-level mutations of `source`: deleting, inserting before, or swapping
/// a token with the next, deleting a line, and truncating before a token.
fn mutations(source: &Source) -> Vec<Mutation> {
    let text = source.text.as_str();
    let tokens = tokens(text);
    let mut mutations = Vec::new();
    let mut push = |kind: &str, index: usize, edit: Range<usize>, replacement: &str| {
        mutations.push(Mutation {
            name: format!("{}#{kind}@{index}", source.name),
            text: format!("{}{replacement}{}", &text[..edit.start], &text[edit.end..]),
            edit,
        });
    };

    for index in sample(tokens.len()) {
        push("delete", index, tokens[index].clone(), "");
    }
    for index in sample(tokens.len()) {
        let at = tokens[index].start;
        let inserted = format!(" {} ", INSERTED[index % INSERTED.len()]);
        push("insert", index, at..at, &inserted);
    }
    for index in sample(tokens.len().saturating_sub(1)) {
        let (first, second) = (tokens[index].clone(), tokens[index + 1].clone());
        let swapped = format!(
            "{}{}{}",
            &text[second.clone()],
            &text[first.end..second.start],
            &text[first.clone()],
        );
        push("swap", index, first.start..second.end, &swapped);
    }
    let lines = line_ranges(text);
    for index in sample(lines.len()) {
        push("delete-line", index, lines[index].clone(), "");
    }
    for index in sample(tokens.len()) {
        push("truncate", index, tokens[index].start..text.len(), "");
    }
    mutations
}

/// Returns the byte range of each line of `text`, including its line break.
fn line_ranges(text: &str) -> Vec<Range<usize>> {
    let mut start = 0;
    let mut lines = Vec::new();
    for line in text.split_inclusive('\n') {
        lines.push(start..start + line.len());
        start += line.len();
    }
    lines
}
