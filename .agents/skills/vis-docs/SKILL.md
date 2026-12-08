---
name: vis-docs
description: Write or change the Vis manual in resources/vis-docs/, docs/ or the README. How to write simply, what to keep, and the checks.
---

# Write simply

From Paul Graham, "Write Simply" (https://paulgraham.com/simply.html):

- Use plain words and short sentences. Write the way you would say it to a colleague.
- The reader should see the idea, not the words. Fancy words make the reader work for your sake.
- Many readers know the subject better than they know English. Simple text is for them too.
- Simple text cannot hide a weak idea. That makes it easy to check, for you and for the reader.
- Most editing is cutting. Use a long word or a long sentence only on purpose.

## For the Vis manual

- Say what the thing is in the first sentence. Show an example before the rules about it.
- Keep every fact: each option, default, limit, path, command, key and error with its fix.
- Cut the rest: sentences that repeat the heading, the code block or another page, and
  sentences that fit any project. Each fact lives on one page. Other pages link to it.
- Give the number, not an adverb. Say what the reader must do before a step that costs or deletes.
- Use the real name of each file, flag and command, in code font.

## The page contract

- `resources/vis-docs/site.json` owns the titles, blurbs and order. Every `.md` page must be in it.
- A page starts with `# <title>`, then a short lead. `index.md` has no `#` heading.
- `apropos` searches the title, the lead, the headings and the `When to use` items. Keep the words
  a reader would type there. `When to use` is optional.
- Every relative link and `#anchor` must resolve. Renaming a heading changes its anchor: fix links.
- Some tests run code blocks from the manual. Before you change a code block, search the repo and the
  pinned SDK tests for the page name.

## Checks

1. `git diff`: every option, default, path, command and key of the old text is still somewhere.
2. `cargo test --locked -j2 -p xtask manual`, then `npm ci && npm test` in `apps/vis-docs`.
3. After an OpenAPI change: `cargo run -p xtask -- gen --check`.
