#[path = "../pack.rs"]
mod pack;

fn main() -> std::io::Result<()> {
    pack::pack(&[
        "src/tools.json",
        "src/package.json",
        "jvm/src/com/blockether/vis/lang/clojure/api.clj",
        "jvm/src/com/blockether/vis/lang/clojure/cli.clj",
        "jvm/src/com/blockether/vis/lang/clojure/coverage.clj",
        "jvm/src/com/blockether/vis/lang/clojure/format.clj",
        "jvm/src/com/blockether/vis/lang/clojure/host.clj",
        "jvm/src/com/blockether/vis/lang/clojure/lint.clj",
        "jvm/src/com/blockether/vis/lang/clojure/nrepl_client.clj",
        "jvm/src/com/blockether/vis/lang/clojure/reflection.clj",
        "jvm/src/com/blockether/vis/lang/clojure/repl_manager.clj",
        "jvm/src/com/blockether/vis/lang/clojure/shadow_cljs.clj",
        "jvm/src/com/blockether/vis/lang/clojure/shadow_repl.clj",
        "jvm/src/com/blockether/vis/lang/clojure/test_runner.clj",
        "assets/repl_reader.clj",
        "assets/jvm-preamble.sh",
        "assets/java-launcher",
        "assets/VisTrust.java",
    ])
}
