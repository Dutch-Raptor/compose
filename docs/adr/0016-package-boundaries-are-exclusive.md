# Package boundaries are exclusive

A `compose.toml` establishes a Compose package directory. Source files have one
package owner, package directories cannot contain nested packages, and module
loading cannot escape the package directory. This makes discovery and ownership
consistent for the CLI, checker, and editor without editor-specific entry settings;
cross-package reuse will use explicit dependencies rather than filesystem traversal.
Multiple executable targets may exist in one package and may share source files;
checking starts from each selected entry point without requiring a multi-context
checker. Outside a marked package, a direct-file invocation uses its entry file's
directory as the loading boundary. Shared-library targets remain deferred.
