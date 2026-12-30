import { chipKey } from './chip-reference';
import type { ClipboardEvent } from 'react';
import { isMessageLink } from './message-links';

export const PASTE_INLINE_MAX_CHARS = 80;

export interface ComposerPaste {
  id: string;
  content: string;
  token: string;
}

export type UserMessagePart =
  | { type: 'text'; text: string; key: string }
  | { type: 'file'; text: string; path: string; key: string }
  | { type: 'paste'; summary: string; content: string; key: string }
  | { type: 'image'; summary: string; key: string };

const PLACEHOLDER = /\[Pasted:([a-z]{12}): [^\]]*?\]/g;
// Both `vis-paste` (large text) and `vis-image` (a dropped/pasted picture) collapse
// to a four-backtick fence whose FIRST body line is the `[Pasted]` / `[Image]`
// summary token. The image fence's remaining lines are the temp source path + metadata
// that the TUI reads to redraw the picture — never shown verbatim to the user.
const FENCE = /(?:^|\n)````vis-(paste|image)\n([^\n]*)\n([\s\S]*?)\n````(?=\n|$)/g;
// A BARE image path in the prose: what a channel sends when the picture was not
// collapsed into a `vis-image` fence (an older turn, or a path typed by hand).
// Mirrors the engine's `attachments/image-path-token-pattern`, but requires a
// path separator so an ordinary `logo.png` mentioned in a sentence stays text.
const IMAGE_PATH =
  /(?:^|\s)([^\s"'<>|]*\/[^\s"'<>|]*\.(?:png|jpe?g|gif|webp|bmp))(?=$|[\s.,;:!?)\]}'"])/gi;

export function shouldCollapsePaste(text: string): boolean {
  return text.includes('\n') || (text.length > PASTE_INLINE_MAX_CHARS && !isMessageLink(text));
}

export type AnnotationSource = 'Design' | 'Browser';

export function designLabel(token: string): string | undefined {
  return /^\[Pasted:[a-z]{12}: ((?:Design|Browser) · [^\]\n]+)\]$/.exec(token)?.[1];
}

export function designAnnotation(content: string, label: string, source: AnnotationSource = 'Design'): ComposerPaste {
  const id = chipKey();
  const title = label.replace(/[\][\r\n\u2028\u2029]/g, ' ').trim().slice(0, 80);
  return { id, content, token: `[Pasted:${id}: ${source} · ${title || 'Preview'}]` };
}

export function createComposerPaste(content: string, id = chipKey()): ComposerPaste {
  return { id, content, token: pasteSummary(id, content) };
}

/** A collapsed paste bypasses the editor's plain-text paste handler. */
export function insertPasteReference(
  field: { value: string; selectionStart: number; selectionEnd: number },
  paste: ComposerPaste,
  images: readonly { reference?: string | null }[],
) {
  const { value, selectionStart, selectionEnd } = field;
  const before = value.slice(0, selectionStart);
  const afterImage = images.some(({ reference }) => reference && before.endsWith(reference));
  const prefix = before + (afterImage && !/^\s/.test(paste.content) ? ' ' : '') + paste.token;
  return { text: prefix + value.slice(selectionEnd), caret: prefix.length };
}

export function pasteSummary(id: string, content: string): string {
  const lines = content.split('\n').length;
  return `[Pasted:${id}: ${lines} ${lines === 1 ? 'line' : 'lines'}, ${formatBytes(new TextEncoder().encode(content).byteLength)}]`;
}

export function expandPastePlaceholders(text: string, pastes: Map<string, ComposerPaste>): string {
  return text.replace(
    PLACEHOLDER,
    (whole, rawId: string) => pastes.get(rawId)?.content ?? whole,
  );
}

export function collapsePastePlaceholders(
  text: string,
  pastes: Map<string, ComposerPaste>,
): string {
  return text.replace(PLACEHOLDER, (whole, rawId: string) => {
    const paste = pastes.get(rawId);
    if (!paste) return whole;
    return `\n\`\`\`\`vis-paste\n${designLabel(paste.token) ? paste.token : pasteSummary(paste.id, paste.content)}\n${paste.content}\n\`\`\`\`\n`;
  });
}

/** Undo the display fences, never a lookalike in the model's plain request. */
export function queuedPastes(request: string, preview: string) {
  const pastes = new Map<string, ComposerPaste>();
  const text = preview.replace(FENCE, (fence, kind, summary, content) => {
    const id = /^\[Pasted:([a-z]{12}): /.exec(summary)?.[1];
    if (kind !== 'paste' || !id) return fence;
    const paste = designLabel(summary) ? { id, content, token: summary } : createComposerPaste(content, id);
    pastes.set(id, paste);
    return paste.token;
  });
  if (pastes.size) {
    // Each closing fence adds one newline. Keep newlines authored by the user.
    const restored = text.replace(/(\[Pasted:[a-z]{12}: [^\]]+\])\n/g, '$1');
    if (expandPastePlaceholders(restored, pastes).trim() === request.trim()) return { text: restored, pastes };
  }
  return { text: request, pastes: new Map<string, ComposerPaste>() };
}

export function hasPasteFence(text: string): boolean {
  return text.includes('````vis-paste\n');
}

export function* fileReferences(text: string) {
  for (const match of text.matchAll(/\[Attached File: ([^\r\n\]]+)\]/g)) {
    yield { token: match[0], path: match[1], at: match.index };
  }
}

export function parseUserMessage(text: string): UserMessagePart[] {
  const parts: UserMessagePart[] = [];
  let offset = 0;
  let index = 0;
  for (const match of text.matchAll(FENCE)) {
    const start = match.index ?? 0;
    const prefixStart = text[start] === '\n' ? start + 1 : start;
    if (start > offset)
      parts.push({ type: 'text', text: text.slice(offset, start), key: `text-${index++}` });
    if (match[1] === 'image') {
      // The picture itself renders below from the DB-owned base64 attachment;
      // here we only surface the `[Image: ...]` caption, never the temp path.
      parts.push({
        type: 'image',
        summary: match[2].trim(),
        key: `image-${index++}-${prefixStart}`,
      });
    } else {
      parts.push({
        type: 'paste',
        summary: match[2].trim(),
        content: match[3],
        key: `paste-${index++}-${prefixStart}`,
      });
    }
    offset = start + match[0].length;
    if (text[offset] === '\n') offset += 1;
  }
  if (offset < text.length)
    parts.push({ type: 'text', text: text.slice(offset), key: `text-${index}` });
  const flat = parts.length ? parts : [{ type: 'text', text, key: 'text-0' } as UserMessagePart];
  return flat.flatMap((part): UserMessagePart[] => {
    if (part.type !== 'text') return [part];
    const files: UserMessagePart[] = [];
    let from = 0;
    for (const { token, path, at } of fileReferences(part.text)) {
      if (at > from) files.push(...splitImagePaths({ ...part, text: part.text.slice(from, at), key: `${part.key}-${from}` }));
      files.push({ type: 'file', path, text: token, key: `${part.key}-file-${at}` });
      from = at + token.length;
    }
    if (!from) return splitImagePaths(part);
    if (from < part.text.length) files.push(...splitImagePaths({ ...part, text: part.text.slice(from) }));
    return files;
  });
}

// Collapse every bare image path inside ONE text part into its own chip part,
// keeping the prose around it. The raw text is never mutated upstream, so edit /
// re-send still ships the path that re-attaches the picture.
function splitImagePaths(part: { type: 'text'; text: string; key: string }): UserMessagePart[] {
  const out: UserMessagePart[] = [];
  let offset = 0;
  let index = 0;
  for (const match of part.text.matchAll(IMAGE_PATH)) {
    const path = match[1];
    const start = (match.index ?? 0) + match[0].indexOf(path);
    const before = part.text.slice(offset, start);
    if (before) out.push({ type: 'text', text: before, key: `${part.key}-t${index++}` });
    out.push({
      type: 'image',
      summary: path.slice(path.lastIndexOf('/') + 1),
      key: `${part.key}-i${index++}`,
    });
    offset = start + path.length;
  }
  if (!out.length) return [part];
  const rest = part.text.slice(offset);
  if (rest) out.push({ type: 'text', text: rest, key: `${part.key}-t${index}` });
  return out;
}

// The tags that start a line of a user message. A paste chip sits inside a line.
const ROW_TAGS = new Set(['P', 'DIV', 'LI', 'PRE', 'BLOCKQUOTE', 'H1', 'H2', 'H3', 'H4', 'H5', 'H6', 'TR']);

/**
 * Copy a selection inside the parts of one user message with each closed paste written
 * out whole: the clipboard gets the pasted text, never its `[Pasted]` summary. A
 * selection that leaves the message bubble or touches no chip keeps the native copy.
 */
export function copyWithPastes(event: ClipboardEvent<HTMLElement>): void {
  const root = event.currentTarget;
  const selection = root.ownerDocument.getSelection();
  if (!selection || selection.isCollapsed || !selection.rangeCount) return;
  const range = selection.getRangeAt(0);
  // Selecting the whole bubble starts the range on the bubble, around the parts.
  if (!(root.parentElement ?? root).contains(range.commonAncestorContainer)) return;
  const chips = Array.from(root.querySelectorAll('[data-paste], [data-file-reference], [data-command]'));
  if (!chips.some((paste) => range.intersectsNode(paste))) return;
  const text = selectedText(root, range).replace(/^\n+|\n+$/g, '');
  event.preventDefault();
  event.clipboardData.setData('text/plain', text);
}

/** The selected words of `node`, with each row on its own line. */
function selectedText(node: Node, range: Range): string {
  if (!range.intersectsNode(node)) return '';
  if (node.nodeType === Node.TEXT_NODE) {
    const text = node.textContent ?? '';
    const start = node === range.startContainer ? range.startOffset : 0;
    return text.slice(start, node === range.endContainer ? range.endOffset : text.length);
  }
  if (!(node instanceof Element)) return '';
  if (node.hasAttribute('data-command')) return node.getAttribute('data-command') ?? '';
  if (node.hasAttribute('data-file-reference')) return node.getAttribute('data-file-reference') ?? '';
  // A paste chip, or any part of its label, stands for the whole paste.
  if (node.hasAttribute('data-paste')) return node.querySelector('code')?.textContent ?? '';
  if (node.tagName === 'BR') return '\n';
  let text = '';
  for (const child of Array.from(node.childNodes)) {
    const words = selectedText(child, range);
    if (!words) continue;
    const isRow = child instanceof Element && ROW_TAGS.has(child.tagName);
    // Text between two rows is only the layout of the page.
    if (text && !text.endsWith('\n') && (isRow || words === '\n')) text += '\n';
    if (words !== '\n' || child instanceof Element) text += words + (isRow && !words.endsWith('\n') ? '\n' : '');
  }
  return text;
}

export function pasteChipLabel(summary: string): string {
  return designLabel(summary) ?? 'Pasted';
}

function formatBytes(bytes: number): string {
  if (bytes < 1024) return `${bytes}B`;
  if (bytes < 1024 * 1024) return `${(bytes / 1024).toFixed(1)}KB`;
  return `${(bytes / 1024 / 1024).toFixed(1)}MB`;
}
