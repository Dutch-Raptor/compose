//! Stdio entry point for the Compose language server.

fn main() -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    let (connection, threads) = lsp_server::Connection::stdio();
    let result = compose_lsp::run(&connection);
    drop(connection);
    // On protocol failure, do not wait indefinitely for the client to close stdin.
    result?;
    threads.join()?;
    Ok(())
}
