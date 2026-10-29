//! User-facing source fixes, including interactive snippet placeholders.

use crate::span::HasSpan;
use crate::{Patch, PatchEngine, Span};
use ecow::{EcoString, EcoVec};
use std::ops::Range;

compose_utils::define_id! {
    /// Identity of a linked editable position within one snippet.
    pub struct SnippetTabStop;
}

compose_utils::define_dense_id! {
    /// Position of the plain patch decorated by an interactive snippet.
    pub struct FixPatchIndex;
}

/// Editable text with byte ranges identifying selected, linked placeholders.
/// Plain text is used for previews; snippet syntax is only sent to capable clients.
#[derive(Debug, Clone, Default, PartialEq, Hash, Eq)]
pub struct Snippet {
    text: EcoString,
    placeholders: EcoVec<SnippetPlaceholder>,
}

#[derive(Debug, Clone, PartialEq, Hash, Eq)]
/// One editable region in a [`Snippet`].
pub struct SnippetPlaceholder {
    /// Tab order. Repeated identities are linked editing positions.
    pub tab_stop: SnippetTabStop,
    /// UTF-8 byte range in the snippet's plain text, not in the source file.
    pub range: Range<usize>,
}

impl Snippet {
    /// Appends literal, non-placeholder text.
    pub fn push_text(&mut self, text: &str) {
        self.text.push_str(text);
    }

    /// Reusing a tab stop reuses its first placeholder's default text.
    pub fn push_placeholder(&mut self, tab_stop: SnippetTabStop, default: &str) {
        let default = self
            .placeholders
            .iter()
            .find(|p| p.tab_stop == tab_stop)
            .map_or_else(
                || EcoString::from(default),
                |p| EcoString::from(&self.text[p.range.clone()]),
            );
        let start = self.text.len();
        self.text.push_str(&default);
        self.placeholders.push(SnippetPlaceholder {
            tab_stop,
            range: start..self.text.len(),
        });
    }

    /// Returns the plain text inserted by this snippet.
    pub fn text(&self) -> &str {
        &self.text
    }

    /// Returns placeholder ranges in insertion order.
    pub fn placeholders(&self) -> &[SnippetPlaceholder] {
        &self.placeholders
    }

    /// LSP snippet syntax. The first tab stop is selected; equal tab stops mirror
    /// edits. Use only with negotiated snippet edit support, never as plain text.
    pub fn to_lsp_snippet(&self) -> String {
        fn escape(text: &str, out: &mut String) {
            for ch in text.chars() {
                if matches!(ch, '$' | '}' | '\\') {
                    out.push('\\');
                }
                out.push(ch);
            }
        }
        let mut out = String::new();
        let mut end = 0;
        let mut seen = std::collections::BTreeSet::new();
        for placeholder in &self.placeholders {
            escape(&self.text[end..placeholder.range.start], &mut out);
            out.push_str(&format!("${{{}", placeholder.tab_stop));
            if seen.insert(placeholder.tab_stop) {
                out.push(':');
                escape(&self.text[placeholder.range.clone()], &mut out);
            }
            out.push('}');
            end = placeholder.range.end;
        }
        escape(&self.text[end..], &mut out);
        out.push_str("$0");
        out
    }
}

#[derive(Debug, Clone, PartialEq, Hash, Eq)]
/// Associates an interactive snippet with its equivalent plain patch.
pub struct FixSnippet {
    /// Index of the plain patch replaced by this interactive snippet.
    pub patch: FixPatchIndex,
    /// Interactive snippet sent only to clients that support snippet edits.
    pub snippet: Snippet,
}

#[derive(Debug, Clone, PartialEq, Eq)]
/// Failure to attach an interactive snippet to a fix.
pub enum SnippetFixError {
    /// The insertion target has no concrete source range.
    SpanWithoutRange,
    /// The fix already contains its one permitted interactive edit.
    AlreadyPresent,
}

#[derive(Debug, Clone, PartialEq, Hash, Eq)]
/// User-facing source correction with one or more atomic text patches.
pub struct Fix {
    /// Description shown to the user.
    pub message: EcoString,
    /// Plain-text edits applicable by every client.
    pub patches: EcoVec<Patch>,
    /// Where the fix is presented in diagnostic output.
    pub display: FixDisplay,
    /// The span of the "pre-patched" source the fix is about
    pub span: Span,
    /// At most one interactive edit per fix. Clients without snippet support
    /// retain the plain preview and must not promise cursor selection.
    pub snippet: Option<FixSnippet>,
}

#[derive(Debug, Clone, PartialEq, Hash, Eq)]
/// Placement of a fix in rendered diagnostics.
pub enum FixDisplay {
    /// Attach the fix beside a source span.
    Inline {
        /// The span to attach the label to
        span: Span,
    },
    /// Render the fix after the diagnostic body.
    Footer,
}

/// Incrementally constructs a [`Fix`] and its coordinated patches.
pub struct FixBuilder {
    engine: PatchEngine,
    message: EcoString,
    display: FixDisplay,
    span: Span,
    snippet: Option<FixSnippet>,
}

impl FixBuilder {
    /// Starts a footer fix concerning `span`.
    pub fn new(message: impl Into<EcoString>, span: Span) -> Self {
        FixBuilder {
            engine: PatchEngine::new(),
            message: message.into(),
            display: FixDisplay::Footer,
            span,
            snippet: None,
        }
    }

    /// Selects where the fix is rendered.
    pub fn display(&mut self, display: FixDisplay) -> &mut FixBuilder {
        self.display = display;
        self
    }

    /// Adds a plain insertion at the start of `node`.
    pub fn insert_before(&mut self, node: &impl HasSpan, text: &str) -> &mut FixBuilder {
        _ = self.engine.insert_before(node, text);
        self
    }

    /// Adds a plain insertion at the end of `node`.
    pub fn insert_after(&mut self, node: &impl HasSpan, text: &str) -> &mut FixBuilder {
        _ = self.engine.insert_after(node, text);
        self
    }

    /// Adds the fix's sole interactive insertion after `node`.
    ///
    /// The same plain text is retained as a normal patch for unsupported clients.
    pub fn insert_snippet_after(
        &mut self,
        node: &impl HasSpan,
        snippet: Snippet,
    ) -> Result<&mut Self, SnippetFixError> {
        if self.snippet.is_some() {
            return Err(SnippetFixError::AlreadyPresent);
        }
        let at = node
            .span()
            .range()
            .ok_or(SnippetFixError::SpanWithoutRange)?
            .end;
        let patch = FixPatchIndex::from_index(self.engine.get_patches().len());
        self.engine.add_patch(Patch::Insert {
            at,
            text: snippet.text().into(),
        });
        self.snippet = Some(FixSnippet { patch, snippet });
        Ok(self)
    }

    /// Adds a plain replacement covering `node`.
    pub fn replace_node(&mut self, node: &impl HasSpan, text: &str) -> &mut FixBuilder {
        _ = self.engine.replace_node(node, text);
        self
    }

    /// Adds a deletion covering `node`.
    pub fn delete_node(&mut self, node: &impl HasSpan) -> &mut FixBuilder {
        _ = self.engine.delete_node(node);
        self
    }

    /// Adds an already constructed patch.
    pub fn add_patch(&mut self, patch: Patch) -> &mut FixBuilder {
        self.engine.add_patch(patch);
        self
    }

    /// Snapshots the current builder state as an immutable fix.
    pub fn build(&self) -> Fix {
        Fix {
            message: self.message.clone(),
            patches: self.engine.get_patches(),
            display: self.display.clone(),
            span: self.span,
            snippet: self.snippet.clone(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::FileId;
    use compose_utils::id::IdAllocator;

    #[test]
    fn snippet_preserves_plain_text_unicode_and_linked_selections() {
        let mut snippet = Snippet::default();
        snippet.push_text("é $ \\ : fn(");
        let first = IdAllocator::new().allocate();
        snippet.push_placeholder(first, "{unknown}");
        snippet.push_text(") -> ");
        snippet.push_placeholder(first, "ignored for mirrors");
        assert_eq!(snippet.text(), "é $ \\ : fn({unknown}) -> {unknown}");
        for placeholder in snippet.placeholders() {
            assert_eq!(&snippet.text()[placeholder.range.clone()], "{unknown}");
        }
        assert_eq!(
            snippet.to_lsp_snippet(),
            r"é \$ \\ : fn(${1:{unknown\}}) -> ${1}$0"
        );
    }

    #[test]
    fn a_fix_keeps_plain_patches_and_only_one_interactive_edit() {
        let name = Span::fake(FileId::fake("fix.cmps"), 4..6);
        let declaration = Span::fake(name.id().expect("file"), 0..18);
        let mut snippet = Snippet::default();
        snippet.push_text(": Vec<");
        snippet.push_placeholder(IdAllocator::new().allocate(), "{unknown}");
        snippet.push_text(">");
        let mut builder = FixBuilder::new("annotate", declaration);
        builder.insert_before(&name, "mut ");
        builder
            .insert_snippet_after(&name, snippet.clone())
            .expect("first snippet");
        assert!(matches!(
            builder.insert_snippet_after(&name, snippet),
            Err(SnippetFixError::AlreadyPresent)
        ));
        let fix = builder.build();
        assert_eq!(fix.snippet.as_ref().expect("snippet").patch.index(), 1);
        let mut engine = PatchEngine::new();
        engine.add_patches(fix.patches.iter().cloned());
        assert_eq!(
            engine.apply_all("let é = Vec::new();").expect("apply"),
            "let mut é: Vec<{unknown}> = Vec::new();"
        );
        assert!(
            FixBuilder::new("ordinary edit", name)
                .build()
                .snippet
                .is_none()
        );
    }
}
