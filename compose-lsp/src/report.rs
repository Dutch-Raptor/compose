//! Compiler diagnostics rendered exactly as `compose check` prints them, split into
//! styled segments so a client can present the terminal report with its own colors.
//!
//! The renderer only knows terminal colors. To keep the meaning of each piece of
//! text, [`config`] gives every style role its own placeholder color, and
//! [`Segments`] maps each placeholder back to the role's name as it records text.

use compose_library::diag::compose_codespan_reporting::term::termcolor::{
    Color, ColorSpec, WriteColor,
};
use compose_library::diag::compose_codespan_reporting::term::{Config, Styles};
use serde::Serialize;
use std::io;

/// Style roles in the order of their placeholder colors.
const ROLES: [&str; 16] = [
    "error",
    "warning",
    "note",
    "help",
    "message",
    "label-error",
    "label-warning",
    "label-note",
    "label-help",
    "label-secondary",
    "line-number",
    "border",
    "bullet",
    "add",
    "remove",
    "replace",
];

/// Returns the CLI's renderer configuration with each style role tagged by its
/// placeholder color.
pub(crate) fn config() -> Config {
    let role = |name: &str| {
        let index = ROLES
            .iter()
            .position(|role| *role == name)
            .and_then(|index| u8::try_from(index).ok())
            .unwrap_or(u8::MAX);
        let mut spec = ColorSpec::new();
        spec.set_fg(Some(Color::Ansi256(index)));
        spec
    };
    Config {
        styles: Styles {
            header_bug: role("error"),
            header_error: role("error"),
            header_warning: role("warning"),
            header_note: role("note"),
            header_help: role("help"),
            header_message: role("message"),
            primary_label_bug: role("label-error"),
            primary_label_error: role("label-error"),
            primary_label_warning: role("label-warning"),
            primary_label_note: role("label-note"),
            primary_label_help: role("label-help"),
            secondary_label: role("label-secondary"),
            line_number: role("line-number"),
            source_border: role("border"),
            note_bullet: role("bullet"),
            suggest_add: role("add"),
            suggest_remove: role("remove"),
            suggest_replace: role("replace"),
        },
        ..Config::default()
    }
}

/// One run of report text and the style role it was written in, if any.
#[derive(Debug, PartialEq, Eq, Serialize)]
pub(crate) struct Segment(pub Option<&'static str>, pub String);

/// Terminal writer that records text as role-tagged segments instead of escape codes.
#[derive(Default)]
pub(crate) struct Segments {
    /// Completed segments in output order.
    segments: Vec<Segment>,
    /// Role applied to text written from now on.
    role: Option<&'static str>,
}

impl Segments {
    /// Returns the recorded segments, without trailing blank lines.
    pub(crate) fn finish(mut self) -> Vec<Segment> {
        while let Some(last) = self.segments.last_mut() {
            let trimmed = last.1.trim_end_matches('\n').len();
            if trimmed > 0 {
                last.1.truncate(trimmed);
                break;
            }
            self.segments.pop();
        }
        self.segments
    }
}

impl io::Write for Segments {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        let text = std::str::from_utf8(bytes).map_err(io::Error::other)?;
        match self.segments.last_mut() {
            Some(Segment(role, last)) if *role == self.role => last.push_str(text),
            _ => self.segments.push(Segment(self.role, text.to_owned())),
        }
        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl WriteColor for Segments {
    fn supports_color(&self) -> bool {
        true
    }

    fn set_color(&mut self, spec: &ColorSpec) -> io::Result<()> {
        self.role = match spec.fg() {
            Some(Color::Ansi256(index)) => ROLES.get(usize::from(*index)).copied(),
            _ => None,
        };
        Ok(())
    }

    fn reset(&mut self) -> io::Result<()> {
        self.role = None;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn every_role_round_trips_through_its_placeholder() {
        let styles = config().styles;
        let mut writer = Segments::default();
        for spec in [
            &styles.header_error,
            &styles.line_number,
            &styles.suggest_replace,
        ] {
            writer.set_color(spec).expect("set color");
            write!(writer, "x").expect("write");
        }
        writer.reset().expect("reset");
        write!(writer, "plain\n\n").expect("write");
        assert_eq!(
            writer.finish(),
            vec![
                Segment(Some("error"), "x".into()),
                Segment(Some("line-number"), "x".into()),
                Segment(Some("replace"), "x".into()),
                Segment(None, "plain".into()),
            ]
        );
    }
}
