import { useEffect } from "react";
import { FilePanel } from "../components/FilePanel";
import { FilePreview } from "../components/FilePreview";
import { Markdown } from "../components/ChatContent";
import type { GatewayClient } from "../lib/gateway";
import type { FileComment } from "../lib/file-comments";
import { OpenPathContext } from "../lib/open-path";

const frame = () => new Promise<void>((resolve) => setTimeout(resolve, 50));

const RUST = `use std::collections::HashMap;

/// Count each word of \`text\`.
pub fn count(text: &str) -> HashMap<&str, usize> {
    let mut counts = HashMap::new();
    for word in text.split_whitespace() {
        *counts.entry(word).or_insert(0) += 1; // one more
    }
    counts
}

#[cfg(test)]
mod tests {
    #[test]
    fn counts_words() {
        assert_eq!(super::count("a b a")["a"], 2);
    }
}`.split("\n");

const LINKS = `The fix is in [file_link.rs](file:///Users/ana/vis/apps/vis-tui/crates/vis-tui-text/src/file_link.rs#L12) and [\`ChatContent.tsx:676\`](/Users/ana/vis/apps/vis-companion/src/components/ChatContent.tsx:676).

- Pull request: <https://github.com/blockether/vis/pull/412>
- Commit: <https://github.com/blockether/vis/commit/bf1256e8b0c1>
- The [repository](https://github.com/blockether/vis), and the [docs](https://example.com/docs).
- The [look folder](file:///Users/ana/vis/apps/vis-companion/look/).
- Bare: https://github.com/blockether/vis/issues/9`;

const COMMENTS: FileComment[] = [
  {
    id: "c1",
    path: "/Users/ana/vis/crates/gateway/vis-engine/src/count.rs",
    start: 5,
    end: 7,
    body: "Use a fold here, it reads better.",
    quote: RUST.slice(4, 7),
  },
  {
    id: "c2",
    path: "/Users/ana/vis/README.md",
    start: 1,
    end: 1,
    body: "Say what Vis is first.",
    quote: ["# Vis"],
  },
];

/** A fake gateway that reads every path as the same Rust file. */
const client = {
  readPath: (_sid: string, path: string, line?: number) =>
    Promise.resolve({
      kind: "text",
      path,
      line: line ?? 1,
      first_line: 1,
      lines: RUST,
      is_truncated: false,
      size_bytes: 400,
    }),
  openPath: () => Promise.resolve({ path: "", is_open: true }),
  fileOpeners: () =>
    Promise.resolve([
      { id: "finder", label: "Finder" },
      { id: "vscode", label: "VS Code" },
      { id: "zed", label: "Zed" },
      { id: "terminal", label: "Terminal" },
    ]),
} as unknown as GatewayClient;

/** The side panel of open files, the file sheet, and links in an answer. States: code, preview, links. */
export function FilePanelScene({
  state,
  ready,
}: {
  state: string;
  ready: () => void;
}) {
  useEffect(() => {
    void (async () => {
      await frame();
      await frame();
      ready();
    })();
  }, [ready, state]);
  if (state === "preview")
    return (
      <FilePreview
        client={client}
        sid="s1"
        path="/Users/ana/vis/crates/gateway/vis-engine/src/count.rs"
        line={6}
        onClose={() => {}}
      />
    );
  if (state === "links")
    return (
      <OpenPathContext.Provider value={() => {}}>
        <div className="mx-auto max-w-3xl p-(--layout-lg) type-copy">
          <Markdown>{LINKS}</Markdown>
        </div>
      </OpenPathContext.Provider>
    );
  return (
    <div className="ml-auto h-[640px] max-w-[560px] border-l border-edge-strong">
      <FilePanel
        client={client}
        sid="s1"
        files={[
          { path: "/Users/ana/vis/crates/gateway/vis-engine/src/count.rs", line: 6 },
          { path: "/Users/ana/vis/contract/fixtures/file-links.json" },
          { path: "/Users/ana/vis/README.md" },
        ]}
        active="/Users/ana/vis/crates/gateway/vis-engine/src/count.rs"
        onSelect={() => {}}
        onCloseFile={() => {}}
        onClose={() => {}}
        comments={COMMENTS}
        onPrompt={() => {}}
      />
    </div>
  );
}
