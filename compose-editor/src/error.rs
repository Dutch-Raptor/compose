//! Terminal and I/O failures exposed by the editor API.

use thiserror::Error;

#[derive(Error, Debug)]
pub enum Error {
    #[error("IO error")]
    Io(#[from] std::io::Error),
    #[error("Terminal error: {0}")]
    Terminal(#[from] crossterm::ErrorKind),
    #[allow(
        dead_code,
        reason = "the public fallback variant remains available to custom renderer integrations"
    )]
    #[error("Unknown error")]
    Unknown,
}

pub type Result<T> = std::result::Result<T, Error>;
