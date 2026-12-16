export type ReviewDiffRow = { text: string; kind: 'meta' | 'context' | 'add' | 'remove'; line?: number };

/** Only live-side lines have a line number in the Review wire format. */
export function reviewDiffRows(diff: string): ReviewDiffRow[] {
  if (!diff) return [];
  const lines = diff.split('\n');
  if (lines.at(-1) === '') lines.pop();
  let line = 0;
  let oldLeft = 0;
  let newLeft = 0;
  return lines.map((text): ReviewDiffRow => {
    const hunk = /^@@ -\d+(?:,(\d+))? \+(\d+)(?:,(\d+))? @@/.exec(text);
    if (hunk) {
      oldLeft = Number(hunk[1] ?? 1);
      line = Number(hunk[2]);
      newLeft = Number(hunk[3] ?? 1);
    } else if (oldLeft > 0 && text.startsWith('-')) {
      oldLeft -= 1;
      return { kind: 'remove', text };
    } else if (newLeft > 0 && text.startsWith('+')) {
      newLeft -= 1;
      return { kind: 'add', text, line: line++ };
    } else if (oldLeft > 0 && newLeft > 0 && text.startsWith(' ')) {
      oldLeft -= 1;
      newLeft -= 1;
      return { kind: 'context', text, line: line++ };
    }
    return { kind: 'meta', text };
  });
}
