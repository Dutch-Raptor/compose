//! Stdio transport for the language server.
//!
//! `compose-lsp` performs no I/O itself; this host frames its messages over
//! stdin and stdout. Standard output is reserved for protocol messages.

use crate::error::CliError;

/// Serves one language-server session until the client exits.
pub(crate) fn serve() -> Result<(), CliError> {
    let (connection, threads) = lsp_server::Connection::stdio();
    let sender = connection.sender.clone();
    let files = std::sync::Arc::new(compose_project::DiskFiles);
    let result = compose_lsp::serve(files, &connection.receiver, |message| sender.send(message));
    drop(sender);
    drop(connection);
    // On protocol failure, do not wait indefinitely for the client to close stdin.
    result.map_err(|error| CliError::Lsp(error.to_string()))?;
    threads
        .join()
        .map_err(|error| CliError::Lsp(error.to_string()))
}
