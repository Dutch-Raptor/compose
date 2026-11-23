# Builds the Compose website image served on Fly.io.
#
# The Rust stage builds the language server as WebAssembly, the rendered
# diagnostic-code explanations, the API documentation, and the site server. The web stage builds the static site
# around that WebAssembly module. The final image holds only the server binary
# and the files it serves.

FROM rust:1-bookworm AS rust
# Must match the wasm-bindgen version pinned in compose-wasm/Cargo.toml.
ARG WASM_BINDGEN_VERSION=0.2.130
RUN rustup target add wasm32-unknown-unknown \
 && cargo install wasm-bindgen-cli --version "${WASM_BINDGEN_VERSION}" --locked
WORKDIR /src
COPY . .
RUN cargo build --package compose-wasm --target wasm32-unknown-unknown --profile wasm \
 && wasm-bindgen --target web --no-typescript --out-dir /out/wasm \
      target/wasm32-unknown-unknown/wasm/compose_wasm.wasm \
 && cargo build --release --package compose-cli --bin compose \
 && mkdir /out/generated \
 && target/release/compose explain --format json > /out/generated/explanations.json \
 && cargo doc \
 && cp -r target/doc /out/api \
 && cargo build --release --package compose-site-server \
 && cp target/release/compose-site-server /out/

FROM node:24-bookworm-slim AS web
RUN npm install --global pnpm@10.34.9
WORKDIR /src
COPY examples examples
COPY web/package.json web/pnpm-lock.yaml web/
RUN cd web && pnpm install --frozen-lockfile
COPY web web
COPY --from=rust /out/wasm web/src/wasm
COPY --from=rust /out/generated web/src/generated
RUN cd web && pnpm build

FROM debian:bookworm-slim
RUN useradd --system --no-create-home site
COPY --from=rust /out/compose-site-server /usr/local/bin/
COPY --from=rust /out/api /srv/api
COPY --from=web /src/web/dist /srv/site
ENV SITE_DIR=/srv/site API_DOCS_DIR=/srv/api PORT=8080
EXPOSE 8080
USER site
CMD ["compose-site-server"]
