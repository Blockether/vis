import { fromMarkdown } from 'mdast-util-from-markdown';

const FENCE = /^ {0,3}(`{3,}|~{3,})/;
const ITEM = /^(?:[-+*]|\d{1,9}[.)])(?:[ \t]|$)/;
const INDENT = /^[ \t]/;

function closesFence(fence: string, line: string): boolean {
  const match = FENCE.exec(line);
  return Boolean(
    match &&
      match[1][0] === fence[0] &&
      match[1].length >= fence.length &&
      !line.slice(match[0].length).trim(),
  );
}

/**
 * True when an authored line break between two lines starts a new block. Indented
 * lines, list items after list lines, table rows and quotes stay joined.
 */
function blockBreak(prev: string, line: string): boolean {
  return (
    prev.trim() !== '' &&
    line.trim() !== '' &&
    !INDENT.test(line) &&
    !(ITEM.test(line) && (ITEM.test(prev) || INDENT.test(prev))) &&
    !(line.includes('|') && prev.includes('|')) &&
    !(line.startsWith('>') && prev.startsWith('>')) &&
    !/^(?:=+|-+)[ \t]*$/.test(line)
  );
}

/**
 * Council text as Markdown where each authored line break outside a fence is a block
 * break. Agents write one line for each point; CommonMark would run those lines
 * together.
 */
export function councilMarkdown(text: string): string {
  const out: string[] = [];
  let prev: string | null = null;
  let fence = '';
  for (const line of text.replace(/\r\n?/g, '\n').split('\n')) {
    if (!fence && prev !== null && blockBreak(prev, line)) out.push('');
    out.push(line);
    fence = fence ? (closesFence(fence, line) ? '' : fence) : (FENCE.exec(line)?.[1] ?? '');
    prev = line;
  }
  return out.join('\n');
}

// An ATX heading line, such as `## Goal`.
const HEADING = /^ {0,3}#{1,6}(?:[ \t]|$)/;

/**
 * The first line of Markdown `text` that says something, on one row without its markers. A
 * heading only names a part, so the line under it wins: `# Goal\nFix the parser.` gives
 * `Fix the parser.`. Text of headings alone gives its first heading.
 */
export function leadLine(text: string): string {
  const lines = text.split(/\r\n?|\n/).filter((line) => line.trim());
  const lead = lines.find((line) => !HEADING.test(line)) ?? lines[0];
  return lead ? councilLine(lead) : '';
}

type MarkdownNode = { type: string; value?: string; alt?: string | null; children?: MarkdownNode[] };

// The nodes that end a run of text on a one-line row.
const LINE_BREAKS = new Set(['paragraph', 'heading', 'code', 'listItem', 'blockquote', 'thematicBreak', 'break']);
// Inline marks a row keeps, with the marker it writes again.
const MARKS: Record<string, string> = { strong: '**', emphasis: '*', delete: '~~' };

/** Text as Markdown that reads as itself. */
export function escapeMarkdown(text: string): string {
  return text.replace(/[\\`*_~[\]<>]/g, '\\$&');
}

/** A code span that holds `value`, also when it contains backticks. */
function codeSpan(value: string): string {
  const ticks = '`'.repeat(Math.max(0, ...Array.from(value.matchAll(/`+/g), (run) => run[0].length)) + 1);
  const pad = value.startsWith('`') || value.endsWith('`') ? ' ' : '';
  return `${ticks}${pad}${value}${pad}${ticks}`;
}

/**
 * Council text as one line of inline Markdown, as a row shows it: blocks become one line, a
 * space parts two blocks and a list item starts with `• `. Bold, italic, struck text and code
 * keep their marks, so the row renders them. Mirrors the row text of the TUI agent team.
 */
export function councilLine(text: string): string {
  const walk = (node: MarkdownNode): string => {
    let out = node.type === 'listItem' ? ' • ' : '';
    if (node.type === 'image') out += escapeMarkdown(node.alt ?? '');
    else if (node.type === 'inlineCode') out += codeSpan(node.value ?? '');
    else if (node.type !== 'html' && typeof node.value === 'string') out += escapeMarkdown(node.value);
    const inner = node.children?.map(walk).join('') ?? '';
    const mark = MARKS[node.type];
    out += mark && inner.trim() ? `${mark}${inner.trim()}${mark}` : inner;
    return LINE_BREAKS.has(node.type) ? `${out} ` : out;
  };
  return walk(fromMarkdown(councilMarkdown(text)) as MarkdownNode).replace(/\s+/g, ' ').trim();
}
