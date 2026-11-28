//! Parsed fenced blocks and their documentation-testing directives.

use compose_test_support::{AnalysisContract, Stage};
use std::collections::VecDeque;

/// Parsed metadata attached to a fenced Markdown block.
///
/// The parser validates combinations that would make fixture ownership or
/// expectations ambiguous, so consumers may treat these fields as one contract.
#[derive(Clone, Debug)]
pub(crate) struct BlockHeader {
    pub example: Option<String>,
    pub entrypoint: Option<String>,
    pub file: Option<String>,
    pub module: bool,
    pub returns: Option<String>,
    pub contract: AnalysisContract,
    pub lang: String,
    pub expected_errors: Vec<String>,
    pub expected_warnings: Vec<String>,
    pub stdout: bool,
}

/// Parses and validates the token language used in fenced-block info strings.
///
/// Returns an error for duplicate options, invalid source-context combinations,
/// incomplete recovery contracts, or unexpected tokens.
pub(crate) fn parse_block_header(header: &str) -> Result<BlockHeader, String> {
    HeaderParser::new(header).parse()
}

/// Mutable parse state for one fenced-block info string.
struct HeaderParser {
    tokens: VecDeque<String>,
    lang: Option<String>,
    expected_errors: Vec<String>,
    expected_warnings: Vec<String>,
    stdout: DirectivePresence,
    example: Option<String>,
    entrypoint: Option<String>,
    file: Option<String>,
    module: DirectivePresence,
    returns: Option<String>,
    target: Stage,
    stage_seen: DirectivePresence,
    upstream: Vec<(Stage, Vec<String>)>,
    recovery: DirectivePresence,
}

/// Whether a marker-style directive has occurred in the current header.
#[derive(Clone, Copy, Default)]
enum DirectivePresence {
    /// The directive has not occurred.
    #[default]
    Absent,
    /// The directive occurred exactly once.
    Present,
}

impl DirectivePresence {
    /// Records the directive or reports its second occurrence.
    fn mark(&mut self, duplicate: &str) -> Result<(), String> {
        if self.is_present() {
            return Err(duplicate.into());
        }
        *self = Self::Present;
        Ok(())
    }

    /// Reports whether the directive occurred.
    const fn is_present(self) -> bool {
        matches!(self, Self::Present)
    }
}

impl HeaderParser {
    /// Tokenizes `header` and initializes the default run-stage contract.
    fn new(header: &str) -> Self {
        Self {
            tokens: tokenize(header),
            lang: None,
            expected_errors: vec![],
            expected_warnings: vec![],
            stdout: DirectivePresence::Absent,
            example: None,
            entrypoint: None,
            file: None,
            module: DirectivePresence::Absent,
            returns: None,
            target: Stage::Run,
            stage_seen: DirectivePresence::Absent,
            upstream: vec![],
            recovery: DirectivePresence::Absent,
        }
    }

    /// Parses all directives before validating their combined contract.
    fn parse(mut self) -> Result<BlockHeader, String> {
        while let Some(token) = self.tokens.pop_front() {
            self.parse_token(&token)?;
        }
        self.finish()
    }

    /// Applies one leading token and consumes any arguments it owns.
    fn parse_token(&mut self, token: &str) -> Result<(), String> {
        match token {
            "example" | "entrypoint" | "file" | "stage" => self.parse_named(token),
            "returns" => self.parse_return_type(),
            "module" => self.module.mark("duplicate module marker"),
            "recovery" => self.recovery.mark("duplicate recovery marker"),
            "upstream" => self.parse_upstream(),
            "error" => {
                self.expected_errors.extend(
                    parse_code_list(&mut self.tokens).ok_or("expected (...) after `error`")?,
                );
                Ok(())
            }
            "warn" => {
                self.expected_warnings.extend(
                    parse_code_list(&mut self.tokens).ok_or("expected (...) after `warn`")?,
                );
                Ok(())
            }
            "stdout" => self.stdout.mark("`stdout` specified twice"),
            other if self.lang.is_none() => {
                self.lang = Some(other.to_string());
                Ok(())
            }
            other => Err(format!("unexpected token `{other}`")),
        }
    }

    /// Parses a directive that accepts exactly one parenthesized value.
    fn parse_named(&mut self, name: &str) -> Result<(), String> {
        let values = parse_code_list(&mut self.tokens).ok_or("expected one parenthesized value")?;
        if values.len() != 1 {
            return Err(format!("{name} needs one value"));
        }
        let value = values.into_iter().next().expect("length checked above");
        let slot = match name {
            "example" => &mut self.example,
            "entrypoint" => &mut self.entrypoint,
            "file" => &mut self.file,
            "stage" => {
                if self.stage_seen.is_present() {
                    return Err("duplicate stage".into());
                }
                self.stage_seen = DirectivePresence::Present;
                self.target = Stage::parse(&value).ok_or("unknown analysis stage")?;
                return Ok(());
            }
            _ => unreachable!("caller restricts named directives"),
        };
        if slot.replace(value).is_some() {
            return Err(format!("duplicate {name}"));
        }
        Ok(())
    }

    /// Parses a possibly nested type expression from `returns(...)`.
    fn parse_return_type(&mut self) -> Result<(), String> {
        if self.tokens.pop_front().as_deref() != Some("(") {
            return Err("returns needs a parenthesized type".into());
        }
        let mut depth = 1;
        let mut ty = Vec::new();
        while let Some(part) = self.tokens.pop_front() {
            depth += usize::from(part == "(");
            depth -= usize::from(part == ")");
            if depth == 0 {
                break;
            }
            ty.push(part);
        }
        if depth != 0 || ty.is_empty() || self.returns.replace(ty.join(" ")).is_some() {
            return Err("invalid or duplicate return type".into());
        }
        Ok(())
    }

    /// Parses one upstream recovery-stage expectation.
    fn parse_upstream(&mut self) -> Result<(), String> {
        let values = parse_code_list(&mut self.tokens).ok_or("upstream needs (stage,codes...)")?;
        let stage = values
            .first()
            .and_then(|value| Stage::parse(value))
            .ok_or("upstream needs an analysis stage")?;
        self.upstream.push((stage, values[1..].to_vec()));
        Ok(())
    }

    /// Validates cross-directive invariants and builds the consumer contract.
    fn finish(self) -> Result<BlockHeader, String> {
        if self.entrypoint.is_some() && self.file.is_some() {
            return Err("a fence cannot be both entrypoint and file".into());
        }
        if self.file.is_some() && self.example.is_none() {
            return Err("file fences need an example identifier".into());
        }
        if self.file.is_some() && self.file_has_expectations() {
            return Err(
                "file fences contain module source; place expectations on the entrypoint".into(),
            );
        }
        if self.module.is_present() && self.returns.is_some() {
            return Err("module source declares its own return types".into());
        }
        if self.recovery.is_present() == self.upstream.is_empty() {
            return Err("recovery requires explicit upstream expectations".into());
        }
        let contract = self.analysis_contract()?;
        Ok(BlockHeader {
            example: self.example,
            entrypoint: self.entrypoint,
            file: self.file,
            module: self.module.is_present(),
            returns: self.returns,
            contract,
            lang: self.lang.unwrap_or_else(|| "text".into()),
            expected_errors: self.expected_errors,
            expected_warnings: self.expected_warnings,
            stdout: self.stdout.is_present(),
        })
    }

    /// Reports whether a file-only fence contains entrypoint expectations.
    const fn file_has_expectations(&self) -> bool {
        self.returns.is_some()
            || self.stage_seen.is_present()
            || self.recovery.is_present()
            || !self.upstream.is_empty()
            || !self.expected_errors.is_empty()
            || !self.expected_warnings.is_empty()
            || self.stdout.is_present()
    }

    /// Builds the ordered stage contract after validating recovery stages.
    fn analysis_contract(&self) -> Result<AnalysisContract, String> {
        let mut contract = AnalysisContract::ordinary(self.target);
        for (stage, codes) in &self.upstream {
            if *stage >= self.target
                || self.target == Stage::Run
                || contract.upstream.contains_key(stage)
            {
                return Err("invalid recovery stage".into());
            }
            contract = contract.recovering(*stage, codes.clone());
        }
        Ok(contract)
    }
}

fn tokenize(header: &str) -> VecDeque<String> {
    header
        .split_whitespace()
        .flat_map(|chunk| {
            // Whitespace alone is insufficient because metadata commonly writes
            // lists without spaces (`error(E0001,E0002)`). Keep punctuation as
            // tokens so the validator does not need to know original spacing.
            let mut tokens = Vec::new();
            let mut buf = String::new();
            for ch in chunk.chars() {
                match ch {
                    '(' | ')' | ',' => {
                        if !buf.is_empty() {
                            tokens.push(buf.clone());
                            buf.clear();
                        }
                        tokens.push(ch.to_string());
                    }
                    _ => buf.push(ch),
                }
            }
            if !buf.is_empty() {
                tokens.push(buf);
            }
            tokens
        })
        .collect()
}

fn parse_code_list(tokens: &mut VecDeque<String>) -> Option<Vec<String>> {
    if tokens.pop_front()?.as_str() != "(" {
        return None;
    }

    let mut codes = Vec::new();
    while let Some(tok) = tokens.pop_front() {
        match tok.as_str() {
            ")" => return Some(codes),
            "," => {}
            code => codes.push(code.to_string()),
        }
    }
    None // missing closing paren
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_error_header() {
        let header =
            parse_block_header("compose error(E0001, E0002)").expect("failed to parse header");
        assert_eq!(header.expected_errors, vec!["E0001", "E0002"]);
        assert_eq!(header.expected_warnings, Vec::<String>::new());
        assert!(!header.stdout);
        assert_eq!(header.lang, "compose");
    }

    #[test]
    fn test_warn_stdout_header() {
        let header =
            parse_block_header("output warn(E0001, E0002) stdout").expect("failed to parse header");
        assert_eq!(header.expected_warnings, vec!["E0001", "E0002"]);
        assert!(header.stdout);
        assert_eq!(header.expected_errors, Vec::<String>::new());
    }
}
