# Legacy JVM native builds

The Clojure gateway used GraalVM Native Image. The current gateway uses Rust. To build the current version from source, see [Runtime distributions](distributions.md).

## Regenerate the reachability metadata

If you maintain the Clojure gateway, follow the [archived build instructions](https://github.com/Blockether/vis/blob/a5de61b7543121c663092ed5a7dc80de6ee1013d/resources/vis-docs/jvm-native-image.md#regenerate-the-reachability-metadata). They include the tracing agent, the metadata cleanup script, and the native test command for that version.
