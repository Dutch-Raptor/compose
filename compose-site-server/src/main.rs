//! Serves the Compose website.
//!
//! The site is static: Astro builds the pages and the playground into one
//! directory, and rustdoc builds the API documentation into another. This
//! server adds what a static host cannot: clean URLs, cache and security
//! headers suited to each kind of file, compression, and a health check. Later
//! features that need storage, such as stored snippets, will live here too.
//!
//! Configuration comes from the environment:
//!
//! - `SITE_DIR`: the Astro output directory, `web/dist` by default.
//! - `API_DOCS_DIR`: the rustdoc output directory, `target/doc` by default.
//! - `PORT`: the TCP port to listen on, 8080 by default.

use axum::Router;
use axum::extract::Request;
use axum::http::header::{self, HeaderName, HeaderValue};
use axum::http::{StatusCode, Uri};
use axum::response::{IntoResponse, Redirect, Response};
use axum::routing::get;
use std::net::{Ipv6Addr, SocketAddr};
use std::path::{Path, PathBuf};
use tower::ServiceExt;
use tower_http::compression::CompressionLayer;
use tower_http::services::ServeDir;
use tower_http::set_header::SetResponseHeaderLayer;

/// Directories the server reads files from.
#[derive(Clone, Debug)]
struct Directories {
    /// Astro's static output.
    site: PathBuf,
    /// Rustdoc's output, served under `/api/`.
    api: PathBuf,
}

/// The content security policy for every response.
///
/// The playground compiles WebAssembly and runs it in a same-origin worker.
/// `CodeMirror` injects its own style elements, so inline styles are allowed;
/// inline scripts are not.
const CONTENT_SECURITY_POLICY: &str = "default-src 'self'; \
     script-src 'self' 'wasm-unsafe-eval'; \
     worker-src 'self'; \
     style-src 'self' 'unsafe-inline'; \
     img-src 'self' data:; \
     font-src 'self'; \
     connect-src 'self'; \
     object-src 'none'; \
     base-uri 'none'; \
     form-action 'self'; \
     frame-ancestors 'none'";

#[tokio::main]
async fn main() -> std::io::Result<()> {
    let directories = Directories {
        site: env_path("SITE_DIR", "web/dist"),
        api: env_path("API_DOCS_DIR", "target/doc"),
    };
    let port = std::env::var("PORT")
        .ok()
        .and_then(|port| port.parse().ok())
        .unwrap_or(8080);
    let address = SocketAddr::from((Ipv6Addr::UNSPECIFIED, port));
    let listener = tokio::net::TcpListener::bind(address).await?;
    axum::serve(listener, app(directories))
        .with_graceful_shutdown(async {
            let _ = tokio::signal::ctrl_c().await;
        })
        .await
}

/// Reads a directory from the environment, falling back to `default`.
fn env_path(name: &str, default: &str) -> PathBuf {
    std::env::var_os(name).map_or_else(|| PathBuf::from(default), PathBuf::from)
}

/// Builds the router for the whole site.
fn app(directories: Directories) -> Router {
    let api = directories.api.clone();
    let site = directories.site;
    Router::new()
        .route("/healthz", get(|| async { "ok" }))
        .route(
            "/api",
            get(|| async { Redirect::permanent("/api/compose/") }),
        )
        .route(
            "/api/",
            get(|| async { Redirect::permanent("/api/compose/") }),
        )
        .route(
            "/api/{*path}",
            get(move |request: Request| serve_api(api.clone(), request)),
        )
        .fallback(move |request: Request| serve_site(site.clone(), request))
        .layer(CompressionLayer::new())
        .layer(header_layer(
            header::CONTENT_SECURITY_POLICY,
            CONTENT_SECURITY_POLICY,
        ))
        .layer(header_layer(header::X_CONTENT_TYPE_OPTIONS, "nosniff"))
        .layer(header_layer(header::REFERRER_POLICY, "no-referrer"))
        .layer(header_layer(
            HeaderName::from_static("cross-origin-opener-policy"),
            "same-origin",
        ))
        .layer(header_layer(
            HeaderName::from_static("permissions-policy"),
            "camera=(), microphone=(), geolocation=(), interest-cohort=()",
        ))
}

/// Serves a file from the rustdoc output, which is mounted at `/api/`.
async fn serve_api(api: PathBuf, request: Request) -> Response {
    let (mut parts, body) = request.into_parts();
    let path = parts.uri.path().strip_prefix("/api").unwrap_or("/");
    if let Ok(uri) = path.parse() {
        parts.uri = uri;
    }
    match ServeDir::new(api)
        .oneshot(Request::from_parts(parts, body))
        .await
    {
        Ok(response) => response.into_response(),
        Err(error) => match error {},
    }
}

/// Adds `name: value` to responses that do not already set it.
fn header_layer(name: HeaderName, value: &'static str) -> SetResponseHeaderLayer<HeaderValue> {
    SetResponseHeaderLayer::if_not_present(name, HeaderValue::from_static(value))
}

/// Serves a page or asset from the Astro output.
///
/// `/playground` serves `playground.html`. Hashed assets under `/_astro/` never
/// change, so browsers may keep them for a year; pages are revalidated on every
/// visit so a deploy takes effect immediately.
async fn serve_site(site: PathBuf, request: Request) -> Response {
    let (mut parts, body) = request.into_parts();
    let path = parts.uri.path().to_owned();
    if let Some(page) = page_path(&site, &path) {
        parts.uri = page;
    }
    let immutable = path.starts_with("/_astro/");
    let request = Request::from_parts(parts, body);
    let not_found = ServeDir::new(&site).fallback(tower::service_fn({
        let site = site.clone();
        move |_| {
            let site = site.clone();
            async move {
                let body = tokio::fs::read(site.join("404.html"))
                    .await
                    .unwrap_or_default();
                Ok::<_, std::convert::Infallible>(
                    (
                        StatusCode::NOT_FOUND,
                        [(header::CONTENT_TYPE, "text/html; charset=utf-8")],
                        body,
                    )
                        .into_response(),
                )
            }
        }
    }));
    let mut response = match not_found.oneshot(request).await {
        Ok(response) => response.into_response(),
        Err(error) => match error {},
    };
    let cache = if immutable {
        "public, max-age=31536000, immutable"
    } else {
        "no-cache"
    };
    response
        .headers_mut()
        .insert(header::CACHE_CONTROL, HeaderValue::from_static(cache));
    response
}

/// Maps an extensionless page path such as `/playground` to its HTML file.
fn page_path(site: &Path, path: &str) -> Option<Uri> {
    let name = path.trim_start_matches('/');
    if name.is_empty() || path.ends_with('/') || Path::new(name).extension().is_some() {
        return None;
    }
    let page = format!("{name}.html");
    site.join(&page)
        .is_file()
        .then(|| format!("/{page}").parse().ok())
        .flatten()
}

#[cfg(test)]
#[allow(
    clippy::unwrap_used,
    reason = "fixture files and requests are built from known-good literals"
)]
mod tests {
    use super::*;
    use axum::body::Body;
    use http_body_util::BodyExt;

    /// Creates a site with a home page, one page, one asset, and API docs.
    fn fixture() -> (PathBuf, Router) {
        let root = std::env::temp_dir().join(format!("compose-site-test-{}", std::process::id()));
        let site = root.join("site");
        let api = root.join("api");
        std::fs::create_dir_all(site.join("_astro")).unwrap();
        std::fs::create_dir_all(api.join("compose")).unwrap();
        std::fs::write(site.join("index.html"), "home").unwrap();
        std::fs::write(site.join("playground.html"), "playground").unwrap();
        std::fs::write(site.join("404.html"), "missing").unwrap();
        std::fs::write(site.join("_astro").join("app.1234.js"), "code").unwrap();
        std::fs::write(api.join("compose").join("index.html"), "docs").unwrap();
        (root, app(Directories { site, api }))
    }

    async fn get(router: &Router, path: &str) -> (StatusCode, axum::http::HeaderMap, String) {
        let response = router
            .clone()
            .oneshot(Request::get(path).body(Body::empty()).unwrap())
            .await
            .unwrap();
        let status = response.status();
        let headers = response.headers().clone();
        let body = response.into_body().collect().await.unwrap().to_bytes();
        (status, headers, String::from_utf8_lossy(&body).into_owned())
    }

    #[tokio::test]
    async fn serves_pages_assets_docs_and_misses() {
        let (root, router) = fixture();

        let (status, headers, body) = get(&router, "/playground").await;
        assert_eq!((status, body.as_str()), (StatusCode::OK, "playground"));
        assert_eq!(headers[header::CACHE_CONTROL], "no-cache");
        assert!(
            headers[header::CONTENT_SECURITY_POLICY]
                .to_str()
                .unwrap()
                .contains("'wasm-unsafe-eval'")
        );

        let (status, _, body) = get(&router, "/").await;
        assert_eq!((status, body.as_str()), (StatusCode::OK, "home"));

        let (_, headers, _) = get(&router, "/_astro/app.1234.js").await;
        assert!(
            headers[header::CACHE_CONTROL]
                .to_str()
                .unwrap()
                .contains("immutable")
        );

        let (status, headers, _) = get(&router, "/api/").await;
        assert_eq!(status, StatusCode::PERMANENT_REDIRECT);
        assert_eq!(headers[header::LOCATION], "/api/compose/");
        let (status, _, body) = get(&router, "/api/compose/").await;
        assert_eq!((status, body.as_str()), (StatusCode::OK, "docs"));

        let (status, _, body) = get(&router, "/nowhere").await;
        assert_eq!((status, body.as_str()), (StatusCode::NOT_FOUND, "missing"));

        let (status, _, body) = get(&router, "/healthz").await;
        assert_eq!((status, body.as_str()), (StatusCode::OK, "ok"));

        std::fs::remove_dir_all(root).unwrap();
    }
}
