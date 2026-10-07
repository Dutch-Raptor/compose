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
    let mut tokens = tokenize(header);
    let mut lang = None;
    let mut expected_errors = Vec::new();
    let mut expected_warnings = Vec::new();
    let mut stdout = false;
    let mut example = None;
    let mut entrypoint = None;
    let mut file = None;
    let mut module = false;
    let mut returns = None;
    let mut target = Stage::Run;
    let mut stage_seen = false;
    let mut upstream = Vec::new();
    let mut recovery = false;

    while let Some(token) = tokens.pop_front() {
        match token.as_str() {
            "example" | "entrypoint" | "file" | "stage" => {
                let values =
                    parse_code_list(&mut tokens).ok_or("expected one parenthesized value")?;
                if values.len() != 1 {
                    return Err(format!("{token} needs one value"));
                }
                let value = values[0].clone();
                match token.as_str() {
                    "example" => {
                        if example.replace(value).is_some() {
                            return Err("duplicate example".into());
                        }
                    }
                    "entrypoint" => {
                        if entrypoint.replace(value).is_some() {
                            return Err("duplicate entrypoint".into());
                        }
                    }
                    "file" => {
                        if file.replace(value).is_some() {
                            return Err("duplicate file".into());
                        }
                    }
                    "stage" => {
                        if stage_seen {
                            return Err("duplicate stage".into());
                        }
                        stage_seen = true;
                        target = Stage::parse(&value).ok_or("unknown analysis stage")?;
                    }
                    _ => unreachable!(),
                }
            }
            "returns" => {
                if tokens.pop_front().as_deref() != Some("(") {
                    return Err("returns needs a parenthesized type".into());
                }
                let mut depth = 1;
                let mut ty = Vec::new();
                while let Some(part) = tokens.pop_front() {
                    if part == "(" {
                        depth += 1;
                    }
                    if part == ")" {
                        depth -= 1;
                    }
                    if depth == 0 {
                        break;
                    }
                    ty.push(part);
                }
                if depth != 0 || ty.is_empty() || returns.replace(ty.join(" ")).is_some() {
                    return Err("invalid or duplicate return type".into());
                }
            }
            "module" => {
                if module {
                    return Err("duplicate module marker".into());
                }
                module = true;
            }
            "recovery" => {
                if recovery {
                    return Err("duplicate recovery marker".into());
                }
                recovery = true;
            }
            "upstream" => {
                let values =
                    parse_code_list(&mut tokens).ok_or("upstream needs (stage,codes...)")?;
                let stage = values
                    .first()
                    .and_then(|v| Stage::parse(v))
                    .ok_or("upstream needs an analysis stage")?;
                upstream.push((stage, values[1..].to_vec()));
            }
            "error" => {
                let codes = parse_code_list(&mut tokens).ok_or("expected (...) after `error`")?;
                expected_errors.extend(codes);
            }
            "warn" => {
                let codes = parse_code_list(&mut tokens).ok_or("expected (...) after `warn`")?;
                expected_warnings.extend(codes);
            }
            "stdout" => {
                if stdout {
                    return Err("`stdout` specified twice".into());
                }
                stdout = true;
            }
            other => {
                if lang.is_none() {
                    lang = Some(other.to_string());
                } else {
                    return Err(format!("unexpected token `{other}`"));
                }
            }
        }
    }

    if entrypoint.is_some() && file.is_some() {
        return Err("a fence cannot be both entrypoint and file".into());
    }
    if file.is_some() && example.is_none() {
        return Err("file fences need an example identifier".into());
    }
    if file.is_some()
        && (returns.is_some()
            || stage_seen
            || recovery
            || !upstream.is_empty()
            || !expected_errors.is_empty()
            || !expected_warnings.is_empty()
            || stdout)
    {
        return Err(
            "file fences contain module source; place expectations on the entrypoint".into(),
        );
    }
    if module && returns.is_some() {
        return Err("module source declares its own return types".into());
    }
    if recovery != !upstream.is_empty() {
        return Err("recovery requires explicit upstream expectations".into());
    }
    let mut contract = AnalysisContract::ordinary(target);
    for (stage, codes) in upstream {
        if stage >= target || target == Stage::Run || contract.upstream.contains_key(&stage) {
            return Err("invalid recovery stage".into());
        }
        contract = contract.recovering(stage, codes);
    }
    Ok(BlockHeader {
        example,
        entrypoint,
        file,
        module,
        returns,
        contract,
        lang: lang.unwrap_or_else(|| "text".into()),
        expected_errors,
        expected_warnings,
        stdout,
    })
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
            "," => continue,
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
        assert!(header.expected_warnings.is_empty());
        assert!(!header.stdout);
        assert_eq!(header.lang, "compose");
    }

    #[test]
    fn test_warn_stdout_header() {
        let header =
            parse_block_header("output warn(E0001, E0002) stdout").expect("failed to parse header");
        assert_eq!(header.expected_warnings, vec!["E0001", "E0002"]);
        assert!(header.stdout);
        assert!(header.expected_errors.is_empty());
    }
}
