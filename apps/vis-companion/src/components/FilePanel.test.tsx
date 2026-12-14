// @vitest-environment jsdom
import {
  cleanup,
  fireEvent,
  render,
  screen,
  waitFor,
  within,
} from "@testing-library/react";
import { afterEach, describe, expect, it, vi } from "vitest";
import type { GatewayClient } from "../lib/gateway";
import { nextActiveFile, withOpenFile, type OpenFile } from "../lib/open-files";
import type { FileComment } from "../lib/file-comments";
import { FilePanel } from "./FilePanel";

afterEach(() => {
  cleanup();
  localStorage.clear();
  vi.unstubAllGlobals();
});

const APP = "/Users/ana/vis/src/app.ts";
const NOTES = "/Users/ana/vis/NOTES.md";

function gateway(): GatewayClient {
  return {
    readPath: vi.fn((_sid: string, path: string, line?: number) =>
      Promise.resolve({
        kind: "text",
        path,
        line: line ?? 1,
        first_line: 1,
        lines:
          path === APP
            ? ["const answer = 42;", "export default answer;"]
            : ["# Notes"],
        is_truncated: false,
        size_bytes: 40,
      }),
    ),
    openPath: vi.fn().mockResolvedValue({ path: APP, is_open: true }),
    fileOpeners: vi.fn().mockResolvedValue([
      { id: "finder", label: "Finder" },
      { id: "vscode", label: "VS Code" },
    ]),
  } as unknown as GatewayClient;
}

function show(
  client: GatewayClient,
  files: OpenFile[],
  active: string | null,
  handlers: Partial<
    Record<"onSelect" | "onCloseFile" | "onClose", (path?: string) => void>
  > = {},
) {
  render(
    <FilePanel
      client={client}
      sid="s1"
      files={files}
      active={active}
      onSelect={handlers.onSelect ?? vi.fn()}
      onCloseFile={handlers.onCloseFile ?? vi.fn()}
      onClose={handlers.onClose ?? vi.fn()}
    />,
  );
}

describe("FilePanel", () => {
  it("keeps only the tab close button for a single file", () => {
    const onCloseFile = vi.fn();
    show(gateway(), [{ path: APP }], APP, { onCloseFile });
    expect(screen.queryByRole("button", { name: "Close files" })).toBeNull();
    fireEvent.click(screen.getByRole("button", { name: "Close app.ts" }));
    expect(onCloseFile).toHaveBeenCalledWith(APP);
  });

  it("shows one tab for each file and the chosen file with code colours at its line", async () => {
    const client = gateway();
    show(client, [{ path: APP, line: 2 }, { path: NOTES }], APP);

    expect(screen.getByRole("button", { name: "Close files" })).toBeVisible();
    const tabs = screen.getAllByRole("tab");
    expect(tabs.map((tab) => tab.textContent)).toEqual(["app.ts", "NOTES.md"]);
    expect(tabs[0]).toHaveAttribute("aria-selected", "true");
    await waitFor(() =>
      expect(document.querySelector('[data-line="2"]')).not.toBeNull(),
    );
    expect(
      document.querySelector('[data-anchor="true"]')?.getAttribute("data-line"),
    ).toBe("2");
    expect(screen.getByText("const")).toHaveClass("text-code-syntax-keyword");
    expect(client.readPath).toHaveBeenCalledWith(
      "s1",
      APP,
      2,
      expect.anything(),
    );
    expect(screen.getByText("L2")).toBeVisible();
  });

  it("chooses and closes tabs, and opens the file in the editor", async () => {
    const client = gateway();
    const onSelect = vi.fn();
    const onCloseFile = vi.fn();
    show(client, [{ path: APP }, { path: NOTES }], APP, {
      onSelect,
      onCloseFile,
    });

    fireEvent.click(screen.getByRole("tab", { name: /NOTES\.md/ }));
    expect(onSelect).toHaveBeenCalledWith(NOTES);
    fireEvent.click(screen.getByRole("button", { name: "Close NOTES.md" }));
    expect(onCloseFile).toHaveBeenCalledWith(NOTES);
    const panel = within(screen.getByRole("tabpanel"));
    fireEvent.click(await panel.findByRole("button", { name: "Open in Finder" }));
    await waitFor(() =>
      expect(client.openPath).toHaveBeenCalledWith("s1", APP, {
        editor: "finder",
        line: undefined,
      }),
    );
  });

  it("opens the file in the app picked from the menu, and keeps that choice", async () => {
    const client = gateway();
    show(client, [{ path: APP, line: 2 }], APP);
    const panel = within(screen.getByRole("tabpanel"));
    fireEvent.click(await panel.findByRole("button", { name: "Open in" }));
    fireEvent.click(screen.getByRole("menuitemradio", { name: "VS Code" }));
    await waitFor(() =>
      expect(client.openPath).toHaveBeenCalledWith("s1", APP, {
        editor: "vscode",
        line: 2,
      }),
    );
    expect(panel.getByRole("button", { name: "Open in VS Code" })).toBeVisible();
    expect(localStorage.getItem("vis.fileOpener")).toBe("vscode");
  });

  it("has no open control on a phone", async () => {
    vi.stubGlobal("navigator", { ...navigator, userAgent: "Mozilla/5.0 (iPhone; CPU iPhone OS 18_0)" });
    const client = gateway();
    show(client, [{ path: APP }], APP);
    await waitFor(() => expect(document.querySelector('[data-line="1"]')).not.toBeNull());
    expect(screen.queryByRole("button", { name: /^Open in/ })).toBeNull();
  });
});

describe("open files", () => {
  it("adds a new file at the end and moves an open file to its new line", () => {
    const files = withOpenFile([{ path: APP }], { path: NOTES });
    expect(files).toEqual([{ path: APP }, { path: NOTES }]);
    expect(withOpenFile(files, { path: APP, line: 9 })).toEqual([
      { path: APP, line: 9 },
      { path: NOTES },
    ]);
  });

  it("shows the neighbour of a closed active tab", () => {
    const files = [{ path: "a" }, { path: "b" }, { path: "c" }];
    expect(nextActiveFile(files, "b", "b")).toBe("c");
    expect(nextActiveFile(files, "c", "c")).toBe("b");
    expect(nextActiveFile(files, "a", "c")).toBe("c");
    expect(nextActiveFile([{ path: "a" }], "a", "a")).toBeNull();
  });

  it("marks lines, keeps a comment under them and prepares one prompt", async () => {
    const client = gateway();
    const comments: FileComment[] = [];
    const onPrompt = vi.fn();
    const view = () => (
      <FilePanel
        client={client}
        sid="s1"
        files={[{ path: APP }, { path: NOTES }]}
        active={APP}
        onSelect={vi.fn()}
        onCloseFile={vi.fn()}
        onClose={vi.fn()}
        comments={comments}
        onAddComment={(comment) =>
          comments.push({ ...comment, id: `c${comments.length}` })
        }
        onDropComment={vi.fn()}
        onPrompt={onPrompt}
      />
    );
    const { rerender } = render(view());
    await waitFor(() =>
      expect(screen.getByRole("button", { name: "Mark line 1" })).toBeVisible(),
    );
    expect(screen.queryByRole("button", { name: /Prepare prompt/ })).toBeNull();

    fireEvent.click(screen.getByRole("button", { name: "Mark line 1" }));
    fireEvent.click(screen.getByRole("button", { name: "Mark line 2" }), {
      shiftKey: true,
    });
    const field = screen.getByRole("textbox", { name: "Comment on L1-2" });
    const submit = screen.getByRole("button", { name: "Comment" });
    expect(field.closest(".comment-panel")).toContainElement(submit);
    fireEvent.change(field, { target: { value: "Inline the answer." } });
    fireEvent.click(submit);
    expect(comments).toEqual([
      {
        id: "c0",
        path: APP,
        start: 1,
        end: 2,
        body: "Inline the answer.",
        quote: ["const answer = 42;", "export default answer;"],
      },
    ]);

    rerender(view());
    expect(screen.getByText("Inline the answer.")).toBeVisible();
    expect(screen.getByLabelText("1 comments")).toBeVisible();
    fireEvent.click(screen.getByRole("button", { name: "Prepare prompt" }));
    expect(onPrompt).toHaveBeenCalledWith(
      expect.stringContaining("/Users/ana/vis/src/app.ts:1-2"),
    );
    expect(onPrompt.mock.calls[0][0]).toContain("Inline the answer.");
  });
});
