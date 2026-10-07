//! Embeddable terminal text editing built on `crossterm`.
//!
//! Start with [`editor::Editor::default`], then call
//! [`editor::Editor::read`] with a keybinding policy. Applications that need a
//! custom layout construct a renderer from [`renderer::full`] and pass it to
//! [`editor::Editor::with_renderer`]. [`Result`] reports terminal and input
//! failures, and [`crossterm`] is re-exported so applications can use the same
//! terminal types as the editor.
//!
//! # Example
//!
//! ```no_run
//! use compose_editor::{Result, editor::{Editor, keybindings::NormalKeybinding}};
//!
//! fn read_prompt() -> Result<String> {
//!     Editor::default().read(NormalKeybinding)
//! }
//! ```

/// Core editor state and keybinding policies.
pub mod editor;
/// Rendering contracts, terminal renderers, and preset styles.
pub mod renderer;

mod error;

mod util;

/// Result type returned by editor and renderer operations.
pub use error::Result;

/// Terminal API used by the editor's public rendering surface.
pub use crossterm;
