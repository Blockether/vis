import { describe, expect, it } from "vitest";
import { commentLines, fileComment, fileCommentsPrompt } from "./file-comments";

describe("file comments", () => {
  it("names one line or a range", () => {
    expect(commentLines({ start: 4, end: 4 })).toBe("L4");
    expect(commentLines({ start: 4, end: 6 })).toBe("L4-6");
  });

  it("gives unique ids", () => {
    const a = fileComment({
      path: "/a.ts",
      start: 1,
      end: 1,
      body: "x",
      quote: [],
    });
    const b = fileComment({
      path: "/a.ts",
      start: 1,
      end: 1,
      body: "x",
      quote: [],
    });
    expect(a.id).not.toBe(b.id);
  });

  it("makes one prompt, grouped by file and in line order", () => {
    const prompt = fileCommentsPrompt([
      fileComment({
        path: "/r/a.ts",
        start: 9,
        end: 9,
        body: "Rename this.",
        quote: ["let x = 1;"],
      }),
      fileComment({
        path: "/r/b.md",
        start: 1,
        end: 2,
        body: " Shorter. ",
        quote: ["# B", "text"],
      }),
      fileComment({
        path: "/r/a.ts",
        start: 2,
        end: 3,
        body: "Why twice?",
        quote: ["a()", "a()"],
      }),
    ]);
    expect(prompt).toBe(
      [
        "Please address my comments on these files.",
        "/r/a.ts:2-3\n```typescript\na()\na()\n```\nWhy twice?",
        "/r/a.ts:9\n```typescript\nlet x = 1;\n```\nRename this.",
        "/r/b.md:1-2\n```markdown\n# B\ntext\n```\nShorter.",
      ].join("\n\n"),
    );
    expect(fileCommentsPrompt([])).toBe("");
  });

  it("cuts a long quote and keeps a fence that the code holds", () => {
    const quote = Array.from({ length: 20 }, (_, n) =>
      n === 0 ? "```" : `line ${n}`,
    );
    const prompt = fileCommentsPrompt([
      fileComment({ path: "/x", start: 1, end: 20, body: "Long.", quote }),
    ]);
    expect(prompt).toContain("````\n```\nline 1");
    expect(prompt).toContain("line 11\n…\n````");
    expect(prompt.startsWith("Please address my comments on this file.")).toBe(
      true,
    );
  });
});
