# Native builds for Java and Clojure extensions

A GraalVM native image runs the Vis engine without a JVM. To add Java or Clojure code to the
engine, compile it into the image. Vis does not load a JAR as a plugin.

## When to use

- **You add Java or Clojure code to the Vis engine.** First
  [add and test it on the JVM](#add-and-test-java-or-clojure-code).
- **People must run your build without Java.** [Build and test the image](#build-and-test-the-image),
  then [package it](#package-and-run-your-build).
- **Code that works on the JVM fails in the native image.**
  [Regenerate the reachability metadata](#regenerate-the-reachability-metadata).
- **The build fails with a certificate error.**
  [Build behind a corporate TLS proxy](#build-behind-a-corporate-tls-proxy).

A gateway, the Python SDK, and a Python extension run on a [prebuilt runtime](distributions.md)
and need no native build. Java and Clojure programs can call the gateway from its [OpenAPI document](index.md#build-in-any-language). For
Python tools, read [Extending Vis](extending.md).

## Prerequisites

- A source checkout, the Clojure CLI, and platform build tools. Run commands from the repository root.
- GraalVM Community Edition at the version in `.graalvm-version`. `bin/require-graalvm` installs
  and selects it. The build rejects Oracle GraalVM and other versions before `native-image` starts.
- At least 16 GB of RAM for the builder JVM, plus room for the OS, dependency cache, and build
  outputs. Do not build on a small production VPS. `VIS_NATIVE_BUILDER_HEAP` caps the builder heap,
  for example at `12g`. Budget for physical RAM even if you set a lower heap cap.
- A builder with the target OS and architecture.

To update managed source without compiling an image, use `vis-agent update --track dev`.

## Add and test Java or Clojure code

1. Add your code under its domain in `src/com/blockether/vis/internal/`. Add its dependencies to `deps.edn`.
2. Register tool bindings through `com.blockether.vis.internal.extension.core`. A Clojure binding
   can call a Java API. Give each exported tool an explicit input contract and output contract.
   Give its Activity a presentation that people can read.
3. If the module has an initializer, add its qualified name as a string to `initialization` in
   `resources/META-INF/vis/manifest.json`. Put it after its dependencies.
4. Under `test/`, verify registration and make real tool calls. Include failure cases.
   Run `clojure -M:test --namespace your.test-ns`.
   Cover the same calls under `test-native/`.

Native compilation cannot find classes that code loads only at run time. Check your library's
reflection, resources, and foreign calls against [Native-image configuration](#native-image-configuration).
Rebuild after each change to JVM code or dependencies.

## Build and test the image

Select the pinned toolchain and compile:

```bash
eval "$(bin/require-graalvm --export)"
clojure -T:build native
```

A native build can take a long time. It writes these files:

| Output | Purpose |
| --- | --- |
| `target/vis` | Compiled native engine |
| `target/vis.build` | Version, source revision, release track, and build time |
| `target/vis-agent-python/` | Required Python worker, native library, and interpreter files |
| `target/vis.jar` | Intermediate JVM artifact, not a native release bundle |

Run the native suite to test tools, HTTP, and Python in the compiled engine:

```bash
clojure -M:test-native
```

Passing JVM tests and a completed `native-image` build do not test the binary. To test another
binary, set `VIS_NATIVE_BIN` to its path and keep `vis-agent-python/` next to it.

## Package and run your build

`bin/stage-release-bundle` replaces `target/release-bundle` and writes the archive you name. Keep
unrelated files out of that directory. Stage the bundle and check its version with a test home
outside your project:

```bash
bin/stage-release-bundle target/vis target/vis-agent-local.tar.gz
export VIS_TEST_HOME="$(mktemp -d)"
export VIS_HOME="$VIS_TEST_HOME/.vis"
HOME="$VIS_TEST_HOME" target/release-bundle/vis-agent \
  -Duser.home="$VIS_TEST_HOME" --version
```

The script stages `target/vis` as `vis-agent-native`. It adds the `vis-agent` launcher, build stamp,
`vis-agent-python/` runtime, and installer. Ship the complete archive. You can run a gateway or start a private engine with SDK stdio. It does not include a terminal client.

`VIS_HOME` isolates Vis state. `-Duser.home` sets the engine's user home, and `HOME` sets the home
for child processes. This separation is not a security sandbox. The process can still
read permitted project files and inherited variables.

Before you start a test gateway, add provider settings and credentials to the test home. For a
deployment, use a service account's permanent home instead. Do not replace or stop a shared
gateway for this test. Pick an unused port and start the gateway:

```bash
unset VIS_GATEWAY_URL VIS_GATEWAY_TOKEN VIS_DB_PATH
HOME="$VIS_TEST_HOME" target/release-bundle/vis-agent \
  -Duser.home="$VIS_TEST_HOME" gateway start \
  --host 127.0.0.1 --port 7890 --require-token
```

The gateway saves state under `$VIS_TEST_HOME/.vis`. Connect an SDK client to use the new tool.
If your Python job owns the engine, pass the staged launcher's absolute path to
`Client.stdio(executable=...)`. That engine uses a temporary session database. See [Python SDK](python-sdk.md).

## Native-image configuration

At build time, GraalVM reads `META-INF/native-image/<group>/<artifact>/` in each dependency JAR.
Each library supplies its own configuration. `reachability-metadata.json` declares reflection,
resources, and FFM downcalls. Libraries such as fff and imaging use the Foreign Function and Memory
API. Each binding JAR enables it with `-H:+ForeignAPISupport` and `--enable-native-access`.

`build.clj` derives the entry points from the manifest's `initialization` vector. The build
initializes Clojure-generated classes at build time, so you do not need `--initialize-at-build-time`
for each namespace.

CPython loads its files from `target/vis-agent-python/`, not the binary. The release bundle includes
that directory, and `bin/vis-agent` points `VIS_PYTHON_NATIVE_PATH` at it.

## Regenerate the reachability metadata

Install the standalone `bb` command and add it to `PATH`. See [Runtime manuals](write-runtime.md#find-runtime-manuals).

1. Run the code with the tracing agent, `-agentlib:native-image-agent=config-merge-dir=…`.
2. Run `bb scripts/clean-reachability.bb` to remove Clojure-internal entries.
3. Run `clojure -M:test-native` against the built binary.

`native_reachability_test` checks the engine's metadata.

## Build behind a corporate TLS proxy

A new GraalVM installation trusts only public root certificates. If a TLS proxy causes
`SunCertPathBuilderException: unable to find valid certification path to requested target`, do not
patch the JDK. Pass the corporate root certificate to the build:

```bash
export VIS_CA_CERT=/etc/ssl/certs/corporate-ca.pem
eval "$(bin/require-graalvm --export)"
clojure -T:build native
```

`bin/require-graalvm` imports the PEM file into a copy of the JDK's `cacerts` under
`${XDG_CACHE_HOME:-~/.cache}/vis`. The script uses it for `curl` and exports `JAVA_TOOL_OPTIONS`
so forked JVMs and `native-image` use it. Run `bin/require-graalvm --truststore` to see the copy's path.

To use an existing keystore, set `VIS_TRUSTSTORE=/path/store.p12`. Set `VIS_TRUSTSTORE_PASSWORD`
and `VIS_TRUSTSTORE_TYPE` if they differ from the defaults `changeit` and `PKCS12`.

## See also

- To add Python tools without an engine build, read [Extending Vis](extending.md).
- To install a build without changing JVM code, read [Runtime distributions](distributions.md).
- To supervise and secure your engine, read [Running a gateway](gateway-service.md).
- To call a tool through a private engine or a shared gateway, read [Python SDK](python-sdk.md).
