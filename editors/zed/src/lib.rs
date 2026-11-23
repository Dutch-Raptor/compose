//! Zed extension entry point for Compose language and server integration.

use zed_extension_api::{self as zed, settings::LspSettings};

/// Resolves and launches `compose lsp` from the user-configured or PATH-installed CLI.
struct ComposeExtension;

impl zed::Extension for ComposeExtension {
    fn new() -> Self {
        Self
    }

    fn language_server_command(
        &mut self,
        language_server_id: &zed::LanguageServerId,
        worktree: &zed::Worktree,
    ) -> zed::Result<zed::Command> {
        let binary = LspSettings::for_worktree(language_server_id.as_ref(), worktree)?.binary;
        let command = binary.as_ref().and_then(|binary| binary.path.clone())
            .or_else(|| worktree.which("compose"))
            .ok_or_else(|| "The Compose CLI was not found. Run `cargo install --path compose-cli --locked` from the Compose repository, or build it with `cargo build -p compose-cli` and set lsp.compose-lsp.binary.path to the `compose` executable.".to_string())?;
        Ok(zed::Command {
            command,
            args: binary
                .as_ref()
                .and_then(|binary| binary.arguments.clone())
                .unwrap_or_else(|| vec!["lsp".into()]),
            env: binary
                .and_then(|binary| binary.env)
                .unwrap_or_default()
                .into_iter()
                .collect(),
        })
    }
}

zed::register_extension!(ComposeExtension);
