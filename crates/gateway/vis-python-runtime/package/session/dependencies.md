# Dependencies for Python extensions

For an extension with no dependencies, omit `requirements.lock`, `wheelhouse/`,
and `wheel-index`.

For an extension with dependencies, put `requirements.lock` at the package root.
List the direct and transitive dependencies for the target runtime and platform.
For each package, add a `name==version --hash=sha256:<wheel hash>` row. Use one or
more SHA-256 hashes per row. Comment lines and backslash line continuations are
allowed. Do not use markers, includes, URLs, or editable installs in the lock.

Select one source for the locked wheels:

- **Local:** Put the `.whl` files directly in `wheelhouse/`. This install does not
  contact an index.
- **Remote:** Put one HTTPS simple index URL with a trailing `/` in `wheel-index`.
  Do not include credentials, a query, or a fragment. The operator must trust the
  package and permit the index and its wheel download hosts in the host install
  network policy. The runtime uses the host proxy and CA bundle. It does not
  read index or CA settings from the extension or the operator's pip config.
  If the install policy blocks a download, permit the required HTTPS hosts or
  supply a local wheelhouse.

The runtime uses pip from the selected Python 3.12 or newer to check wheel
hashes. Install pip for that Python (for example, `python3-pip`). The runtime does
not resolve unlisted dependencies or build from source. It accepts compatible
native wheels. Use wheels without links or `.egg-link` files. The runtime removes
`.pth` files and lists them in the install receipt. It adds the artifact to the
import path without reading site settings or running hooks. Preparation uses a
private temporary directory, not a shared cache. The artifact supplies imports,
not command-line scripts. Its name includes the Python ABI, OS and architecture.
Calls use these imports without network access.
