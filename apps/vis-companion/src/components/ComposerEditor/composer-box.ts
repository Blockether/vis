import type { RefObject } from 'react';

import { caretAt, deleteLetter, editMarkdown, pastInline, touchesHidden, type MarkdownEdit } from '@/lib/markdown-edit';
import { isLiteralLine, readMarkdown, runsWithin, sourceLinks, type HiddenKind, type MarkdownBlock, type MarkdownDoc } from '@/lib/markdown-source';
import { isMessageLink } from '@/lib/message-links';
import { watchTypography } from '@/lib/typography';
import { clearGlyphWidths, measuredText, proseLines, resumePoint, type ProseFlow, type ProseLine } from '@/lib/prose-lines';
import { SESSION_ID_MARKER_PREFIX } from '@/lib/session-id';
import { CODE_DEFAULT_CLASS, highlightSegments } from '@/lib/syntax';
import { textLanguage } from '@/lib/text-language';
import type { SlashCommand } from '@/lib/types';
import type { ComposerMark } from '@/components/MarkChip/MarkChip';
import { blockLook, runLook } from '@/lib/ui/markdown-look';
import { leadingCommand } from '@/lib/slash-catalog';

/**
 * The composer field as the screen reads it: the text and caret of a textarea on an
 * editable box. A marker is one string in `value` and one chip in the box.
 */
export interface ComposerEditorElement extends HTMLDivElement {
  value: string;
  readonly textLength: number;
  /** Commit a menu completion without resetting the history of this draft. */
  complete(text: string, caret: number): void;
  selectionStart: number;
  selectionEnd: number;
  setSelectionRange(start: number, end: number): void;
  readonly disabled: boolean;
}

type Span = { start: number; end: number };

/** A chip in the box: React draws it inside `host`. */
export type ChipHost = { key: string; token: string; host: HTMLElement };

export type ComposerEdit = (editor: ComposerEditorElement, deletedText?: string, inputType?: string, data?: string | null) => void;

export type BoxInput = RefObject<{
  session: boolean;
  catalog: readonly SlashCommand[];
  slashCompleted: boolean;
  marks: ComposerMark[];
  onEdit: ComposerEdit;
  onCaret: (editor: ComposerEditorElement) => void;
  setChips: (chips: ChipHost[]) => void;
}>;

/** A line that this box ends or spaces by hand, because native justification reads badly. */
type LineFix = {
  start: number;
  /** Where the next line starts, after the space that hangs over the edge. */
  next: number;
  /**
   * What stands after the line. A line break keeps the natural gaps, as on the last line of a
   * paragraph. A word that breaks also gets its hyphen, or a mark without width.
   */
  joint: '' | '\n' | '-' | '-\n' | '\u200b';
  /** Pixels between the letters, see `MAX_TRACKING`. */
  tracking: number;
};

/** The text as it stands in the box, and the lines that are already set. */
type Page = {
  text: string;
  doc: MarkdownDoc;
  pieces: Piece[];
  fixes: LineFix[];
  /** Line starts that the box knows. Reading goes on from there while the text grows. */
  starts: number[];
  /** The paragraphs that touch this part have lines to read. */
  unread: Span | null;
};

const EMPTY_DOC: MarkdownDoc = { text: '', runs: [], blocks: [], wraps: [] };

/** One state that undo can bring back. */
type Snapshot = Span & { text: string };

/** A pause this long ends a word for undo. */
const UNDO_PAUSE_MS = 1000;
const UNDO_STEPS = 200;

/**
 * The text, caret and chips of the message box. It is ONE box for three things that finished
 * text gets from three places: chips and links, the Markdown look of `markdown-source`, and
 * the justified lines of `prose-lines`. The browser edits the text. The box changes only the
 * children that no longer match it.
 *
 * The box draws no Markdown marks: `**now**` stands there as bold words. Each mark is an empty
 * element that keeps its characters in `data-source`, so `value` is always the whole source and
 * the caret cannot enter a mark. An edit beside a mark goes through `markdown-edit`.
 */
export class ComposerBox {
  private saved: Span = { start: 0, end: 0 };
  private composing = false;
  private unfolded?: string;
  private pointer = false;
  // One offset at a soft wrap belongs to both the row end and the next row start.
  private rowEnd: number | undefined;
  private hosts = new Map<string, HTMLElement>();
  private chipKeys = '';
  private page: Page = { text: '', doc: EMPTY_DOC, pieces: [], fixes: [], starts: [], unread: null };
  /** The caret that this box set. The page cannot tell the two sides of a hidden mark apart. */
  private placed: { points: readonly unknown[]; span: Span } | null = null;
  /** The caret before the browser puts words at it. */
  private typedAt: number | null = null;
  private width = 0;
  private past: Snapshot[] = [{ text: '', start: 0, end: 0 }];
  private future: Snapshot[] = [];
  /** The direction of the letters typed since `editedAt`: added, removed or neither. */
  private typing = 0;
  private editedAt = 0;
  private readonly chipWatch: MutationObserver;
  private readonly undo: Array<() => void> = [];

  private readonly root: HTMLElement;
  private readonly latest: BoxInput;

  constructor(root: HTMLElement, latest: BoxInput) {
    this.root = root;
    this.latest = latest;
    const box = this;
    const editor = root as ComposerEditorElement;
    Object.defineProperties(root, {
      value: {
        configurable: true,
        get: () => box.read(),
        set: (text: string) => { box.write(String(text)); },
      },
      complete: {
        configurable: true,
        value: (text: string, caret: number) => box.complete(text, caret),
      },
      textLength: { configurable: true, get: () => box.read().length },
      selectionStart: {
        configurable: true,
        get: () => box.selection().start,
        set: (start: number) => { box.select(start, Math.max(start, box.selection().end)); },
      },
      selectionEnd: {
        configurable: true,
        get: () => box.selection().end,
        set: (end: number) => { box.select(Math.min(end, box.selection().start), end); },
      },
      setSelectionRange: {
        configurable: true,
        value: (start: number, end: number) => box.select(start, end),
      },
      disabled: { configurable: true, get: () => root.getAttribute('aria-disabled') === 'true' },
    });
    const document = root.ownerDocument;
    // A chip gets its width when React draws it, and again when a page title arrives.
    this.chipWatch = new MutationObserver(() => this.reset());
    this.undo.push(() => this.chipWatch.disconnect());
    if (typeof ResizeObserver === 'function') {
      const sizes = new ResizeObserver(() => {
        if (root.clientWidth !== this.width) this.reset();
      });
      sizes.observe(root);
      this.undo.push(() => sizes.disconnect());
    }
    const fonts = document.fonts as FontFaceSet | undefined;
    const loaded = () => {
      clearGlyphWidths();
      this.reset();
    };
    this.undo.push(watchTypography(loaded));
    fonts?.addEventListener('loadingdone', loaded);
    this.undo.push(() => fonts?.removeEventListener('loadingdone', loaded));
    const listen = <K extends keyof HTMLElementEventMap>(type: K, run: (event: HTMLElementEventMap[K]) => void) => {
      root.addEventListener(type, run);
      this.undo.push(() => root.removeEventListener(type, run));
    };
    listen('keydown', (event) => {
      this.undoKey(event);
      this.allKey(event);
      this.chipKey(event);
      this.letterKey(event);
    });
    listen('beforeinput', (event) => this.beforeInput(event));
    listen('input', (event) => this.edited(event.inputType, event.data));
    // A test or an autofill sets `value` and fires change, as it would on a textarea.
    listen('change', () => this.edited());
    listen('compositionstart', () => {
      this.composing = true;
      this.typedAt = this.caret();
    });
    listen('compositionend', () => {
      this.composing = false;
      this.edited();
    });
    listen('pointerdown', (event) => {
      this.rowEnd = undefined;
      // A chip opens a dialog. Its return focus must restore the typing position.
      const chip = event.target instanceof Element && event.target.closest('[data-mark]');
      this.pointer = !this.focused() && !chip;
    });
    // A chip's buttons prevent mousedown to keep the keyboard, so the browser starts no
    // selection there. A mouse drag from a chip selects from the chip's start by hand,
    // and the click that ends the drag does not open the chip.
    listen('mousedown', (down) => {
      const host = down.button === 0 && down.target instanceof Element ? down.target.closest<HTMLElement>('[data-mark]') : null;
      if (!host || !root.contains(host)) return;
      let dragged = false;
      const move = (event: MouseEvent) => {
        if (!dragged && Math.hypot(event.clientX - down.clientX, event.clientY - down.clientY) < DRAG_START_PX) return;
        dragged = true;
        const point = document.caretRangeFromPoint?.(event.clientX, event.clientY);
        const parent = host.parentNode;
        if (!point || !parent || !root.contains(point.startContainer)) return;
        const index = Array.prototype.indexOf.call(parent.childNodes, host);
        document.getSelection()?.setBaseAndExtent(parent, index, point.startContainer, point.startOffset);
      };
      const up = () => {
        window.removeEventListener('mousemove', move, true);
        window.removeEventListener('mouseup', up, true);
        if (!dragged) return;
        const swallow = (event: Event) => {
          event.stopPropagation();
          event.preventDefault();
        };
        window.addEventListener('click', swallow, { capture: true, once: true });
        // A release outside the chip fires no click; drop the guard before the next one.
        setTimeout(() => window.removeEventListener('click', swallow, true), 0);
      };
      window.addEventListener('mousemove', move, true);
      window.addEventListener('mouseup', up, true);
    });
    listen('focus', () => {
      // A tap or a click puts the caret where it lands; focus from code restores the old one.
      if (!this.pointer) this.place(this.saved);
      this.pointer = false;
    });
    listen('drop', (event) => {
      // Files are the screen's; the box would draw them as markup.
      if (!this.latest.current.session || event.dataTransfer?.files.length) event.preventDefault();
    });
    const moved = () => {
      const live = this.live();
      const range = live && live.start !== live.end ? document.getSelection()?.getRangeAt(0) : null;
      for (const host of this.hosts.values()) {
        const selected = !!range?.intersectsNode(host);
        host.toggleAttribute('data-selected', selected);
        host.toggleAttribute('data-bare', selected && nativeBand && wrapStart(host));
      }
      if (!live) return;
      this.saved = this.settled(live);
      const now = this.past.at(-1);
      if (now?.text === this.page.text) Object.assign(now, this.saved);
      this.latest.current.onCaret(editor);
    };
    document.addEventListener('selectionchange', moved);
    this.undo.push(() => document.removeEventListener('selectionchange', moved));
  }

  dispose() {
    for (const run of this.undo) run();
  }

  /** The text: runs of text, each chip as its marker, each line break as `\n`. */
  read(): string {
    return piecesOf(this.root, this.root.childNodes.length, this.root);
  }

  write(text: string) {
    if (text === this.read()) return;
    this.rowEnd = undefined;
    this.saved = { start: text.length, end: text.length };
    this.render(text, this.saved);
    // Another text, such as the draft of another session: undo stays inside this one.
    this.past = [{ text, ...this.saved }];
    this.future = [];
  }

  private complete(text: string, caret: number) {
    this.rowEnd = undefined;
    this.saved = { start: caret, end: caret };
    this.render(text, this.saved);
    // A completion can bind an address without changing its visible spelling.
    this.remember(true);
  }

  paste(text: string) {
    const range = this.selection();
    if (!this.latest.current.session) {
      this.apply(editMarkdown(this.doc(), range.start, range.end, text), undefined, 'insertFromPaste');
      return;
    }
    const link = isMessageLink(text);
    const afterWord = link && /[\p{L}\p{N}_]$/u.test(this.read().slice(0, range.start));
    if (afterWord || (this.adjacentChip(range.start, true) && needsSpace(text))) text = ` ${text}`;
    if (link) {
      const next = this.read()[range.end] ?? '';
      // Reuse a following space so the caret lands after it, not before it.
      if (next === ' ') range.end++;
      if (next === ' ' || needsSpace(next)) {
        this.replace(range, `${text} `);
        return;
      }
    }
    this.insert(text);
  }

  /** Puts `text` in place of the selection, as typing would. */
  insert(text: string) {
    const document = this.root.ownerDocument;
    const range = text ? this.selection() : withMarks(this.doc(), this.selection());
    // Native insertText can leave extra breaks on Enter or when replacing a chip.
    if (
      text !== '\n' && !this.includesChip(range) && !touchesHidden(this.doc(), range.start, range.end) && this.focused() && typeof document.execCommand === 'function' &&
      document.execCommand('insertText', false, text)
    ) return;
    this.replace(range, text);
  }

  private includesChip({ start, end }: Span) {
    if (!this.latest.current.session || start === end) return false;
    const text = this.read();
    for (const { at } of markers(this.doc(), this.pattern(text))) {
      if (at >= end) break;
      if (at >= start) return true;
    }
    return false;
  }

  private replace({ start, end }: Span, text: string, deletedText?: string) {
    this.apply(editMarkdown(this.doc(), start, end, text), deletedText);
  }

  private apply({ text, caret }: MarkdownEdit, deletedText?: string, inputType?: string) {
    const isChanged = text !== this.read();
    this.rowEnd = undefined;
    this.saved = { start: caret, end: caret };
    this.render(text, this.saved);
    // A paste of the same words can remove a selected recipient.
    const paste = inputType === 'insertFromPaste';
    if (!isChanged && !paste) return;
    // The file or paste of a deleted marker is gone, so undo must not bring the marker back.
    const lost = deletedText && this.latest.current.marks.some(({ token }) => token && deletedText.includes(token));
    if (lost) this.past = [];
    this.remember(paste);
    this.latest.current.onEdit(this.root as ComposerEditorElement, deletedText, inputType);
  }

  /** The Markdown of the text as it stands in the box now. */
  private doc(): MarkdownDoc {
    const text = this.read();
    return text === this.page.text ? this.page.doc : readMarkdown(text, this.pattern(text));
  }

  /** `span` with a caret where one can type: after the mark that opens its line. */
  private settled({ start, end }: Span, doc = this.page.doc): Span {
    if (start !== end) return { start, end };
    const at = caretAt(doc, start);
    return { start: at, end: at };
  }

  /** Copies the selected text, markers as markers. True when it did. */
  copy(clipboard: DataTransfer, cut: boolean): boolean {
    const { start, end } = this.selection();
    if (start === end) return false;
    const text = this.read();
    // A copy of several lines keeps the look of its first one.
    const mark = this.doc().runs.find((run) => run.hidden === 'line' && run.end === start);
    const from = mark && text.slice(start, end).includes('\n') ? mark.start : start;
    clipboard.setData('text/plain', text.slice(from, end));
    if (cut) this.insert('');
    return true;
  }

  /** Scrolls to the caret after `chip`, when the text ends there. */
  reveal(chip: HTMLElement) {
    const { root } = this;
    const stop = chip.nextSibling;
    if (!this.focused() || !isCaretStop(stop) || [...leavesOf(root)].at(-1)?.node !== stop) return;
    const selection = root.ownerDocument.getSelection();
    if (!selection?.isCollapsed || !stop.contains(selection.anchorNode)) return;
    root.scrollTop = root.scrollHeight;
    // WebKit can paint the caret at the empty host's old position after a wrap.
    if (stop.firstChild instanceof Text && stop.firstChild.data === caretAnchor) {
      selection.collapse(stop.firstChild, caretAnchor.length);
    }
  }

  selection(): Span {
    const live = this.live();
    if (live) this.saved = this.settled(live);
    const length = this.read().length;
    return { start: Math.min(this.saved.start, length), end: Math.min(this.saved.end, length) };
  }

  select(start: number, end: number) {
    const length = this.read().length;
    const from = clamp(start, length);
    this.saved = this.settled({ start: from, end: Math.max(from, clamp(end, length)) }, this.doc());
    if (this.focused()) this.place(this.saved);
  }

  /** Draws the text again when its chips, Markdown or lines changed. Never while composing. */
  normalize() {
    if (this.composing) return;
    this.render(this.read());
  }

  /** Reads every line again: the column, a font or the width of a chip changed. */
  private reset() {
    if (this.composing) return;
    this.page = { ...this.page, fixes: [], starts: [], pieces: [] };
    this.normalize();
  }

  /** Keeps the state after an edit. Letters typed in a row are one step. */
  private remember(separate = false) {
    const text = this.page.text;
    const last = this.past.at(-1);
    if (!separate && last?.text === text) return;
    const now = performance.now();
    const step = text.length - (last?.text.length ?? 0);
    const typing = !separate && Math.abs(step) === 1 ? step : 0;
    // A run of letters or of deletions is one step, and a new word starts the next.
    const isSpace = step === 1 && /\s/.test(text[this.saved.start - 1] ?? '');
    const isSame = typing !== 0 && typing === this.typing && !isSpace && now - this.editedAt < UNDO_PAUSE_MS;
    this.typing = typing;
    this.editedAt = now;
    this.future = [];
    if (isSame && this.past.length > 1) this.past.pop();
    this.past.push({ text, ...this.saved });
    if (this.past.length > UNDO_STEPS) this.past.shift();
  }

  private step(back: boolean) {
    if (back ? this.past.length < 2 : !this.future.length) return;
    if (back) this.future.push(this.past.pop()!);
    else this.past.push(this.future.pop()!);
    const { text, start, end } = this.past[this.past.length - 1];
    this.typing = 0;
    this.rowEnd = undefined;
    this.saved = { start, end };
    this.render(text, this.saved);
    this.latest.current.onEdit(this.root as ComposerEditorElement, undefined, back ? 'historyUndo' : 'historyRedo');
  }

  // The browser cannot undo across children that the box replaced, so the box does it.
  private undoKey(event: KeyboardEvent) {
    if (event.defaultPrevented || event.altKey || this.root.getAttribute('aria-disabled') === 'true' || !(event.metaKey || event.ctrlKey) || this.composing) return;
    const key = event.key.toLowerCase();
    if (key !== 'z' && !(key === 'y' && event.ctrlKey)) return;
    event.preventDefault();
    this.step(key === 'z' && !event.shiftKey);
  }

  /** Select all. The browser would start after the hidden mark of the first line. */
  private allKey(event: KeyboardEvent) {
    if (event.defaultPrevented || event.altKey || event.shiftKey || this.composing || event.key.toLowerCase() !== 'a') return;
    // On a Mac, Control-A goes to the start of the line.
    const { platform } = this.root.ownerDocument.defaultView?.navigator ?? navigator;
    if (!event.metaKey && (!event.ctrlKey || /^(?:Mac|iP)/.test(platform))) return;
    event.preventDefault();
    this.select(0, this.read().length);
  }

  private chipKey(event: KeyboardEvent) {
    if (!this.hosts.size || event.target !== this.root || event.defaultPrevented || this.root.getAttribute('aria-disabled') === 'true') return;
    if (event.altKey || event.ctrlKey || event.metaKey || this.composing || event.isComposing) return;
    if (event.key === 'Backspace' || event.key === 'Delete') {
      this.deleteChip(event, event.key === 'Backspace');
      return;
    }
    const vertical = event.key === 'ArrowUp' || event.key === 'ArrowDown';
    if (!vertical) this.rowEnd = undefined;
    if (vertical && this.root.hasAttribute('aria-controls')) return;
    if (!vertical && event.key !== 'ArrowLeft' && event.key !== 'ArrowRight') return;
    const selection = this.root.ownerDocument.getSelection();
    if (!selection?.focusNode || !this.live() || (!selection.isCollapsed && !event.shiftKey)) return;
    const at = offsetAt(this.root, selection.focusNode, selection.focusOffset);
    const next = vertical
      ? this.verticalChip(at, event.key === 'ArrowUp')
      : this.horizontalChip(at, event.key === 'ArrowLeft');
    if (next === undefined) return;
    event.preventDefault();
    if (event.shiftKey) selection.extend(...pointAt(this.root, next));
    else this.select(next, next);
  }

  // At the start of the box WebKit tells nobody but this handler that a key was pressed.
  private letterKey(event: KeyboardEvent) {
    if (event.key !== 'Backspace' && event.key !== 'Delete') return;
    if (event.defaultPrevented || event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
    if (this.composing || event.isComposing || this.root.getAttribute('aria-disabled') === 'true') return;
    this.deleteLetter(event, event.key === 'Backspace');
  }

  /** Deletes one letter beside a hidden mark. Elsewhere the browser does it. */
  private deleteLetter(event: Event, isBackward: boolean) {
    const at = this.caret();
    const doc = this.doc();
    if (at === null || !doc.runs.some((run) => run.hidden)) return;
    const edit = deleteLetter(doc, at, isBackward);
    if (!touchesHidden(doc, Math.min(at, edit.caret), at + 1)) return;
    event.preventDefault();
    this.apply(edit);
  }

  private horizontalChip(at: number, left: boolean) {
    const chip = this.adjacentChip(at, left);
    if (chip) return left ? chip.start : chip.end;
    // A native step across a line break can also take the chip on the other side.
    const next = at + (left ? -1 : 1);
    if (this.read()[Math.min(at, next)] === '\n' && this.adjacentChip(next, left)) return next;
  }

  // Native arrows can skip an entire row of non-editable chips. Use their
  // rendered edges, not the lengths of the underlying markers, even on wraps.
  private verticalChip(at: number, up: boolean) {
    const edges: { at: number; x: number; rect: DOMRect }[] = [];
    for (const { node, start, end } of leavesOf(this.root)) {
      if (!(node instanceof HTMLElement) || !node.dataset.mark) continue;
      const rect = node.getBoundingClientRect();
      edges.push({ at: start, x: rect.left, rect }, { at: end, x: rect.right, rect });
    }
    if (this.rowEnd !== at) edges.reverse();
    const from = edges.find((edge) => edge.at === at);
    this.rowEnd = undefined;
    const document = this.root.ownerDocument;
    let source = from?.rect;
    if (!source) {
      const caret = document.createRange();
      caret.setStart(...pointAt(this.root, at));
      caret.collapse(true);
      source = caret.getBoundingClientRect?.();
    }
    if (!source?.height) return;
    const x = from?.x ?? source.left;
    const height = parseFloat(getComputedStyle(this.root).lineHeight) || source.height;
    const y = source.top + (up ? -height : height);
    let best: typeof from;
    for (const edge of edges) {
      if (Math.abs(edge.rect.top - y) > height / 2) continue;
      if (x < edge.rect.left || x > edge.rect.right) continue;
      if (!best || Math.abs(edge.x - x) < Math.abs(best.x - x)) best = edge;
    }
    if (!best) {
      if (!from) return;
      const hit = document.caretPositionFromPoint?.(x, y + height / 2);
      const text = hit?.offsetNode;
      if (!text || text.nodeType !== Node.TEXT_NODE) return;
      if (text.parentNode !== this.root && !isRun(text.parentNode) && !isBlockOf(text.parentNode)) return;
      const target = offsetAt(this.root, hit.offsetNode, hit.offset);
      return (up ? target < at : target > at) ? target : undefined;
    }
    if (best.x === best.rect.right) this.rowEnd = best.at;
    const box = this.root.getBoundingClientRect();
    if (best.rect.top < box.top) this.root.scrollTop += best.rect.top - box.top;
    else if (best.rect.bottom > box.bottom) this.root.scrollTop += best.rect.bottom - box.bottom;
    return best.at;
  }

  private adjacentChip(at: number, left: boolean) {
    for (const { node, start, end } of leavesOf(this.root)) {
      if (node instanceof HTMLElement && node.dataset.mark && at === (left ? end : start)) {
        return { start, end, token: node.dataset.mark };
      }
    }
  }

  // Phone keyboards may send beforeinput without a keydown.
  private deleteChip(event: Event, backward: boolean) {
    const range = this.selection();
    if (range.start !== range.end) {
      if (!this.includesChip(range)) return;
      event.preventDefault();
      this.replace(range, '', this.read().slice(range.start, range.end));
      return;
    }
    const chip = this.adjacentChip(pastInline(this.doc(), range.start, backward), backward);
    if (!chip) return;
    event.preventDefault();
    if (backward && chip.token.startsWith('/')) {
      this.unfolded = chip.token;
      this.normalize();
      this.select(chip.end, chip.end);
      return;
    }
    this.replace(chip, '', chip.token);
  }

  private beforeInput(event: InputEvent) {
    if (event.defaultPrevented || !event.cancelable || event.isComposing || this.composing || this.root.getAttribute('aria-disabled') === 'true') return;
    const type = event.inputType;
    this.typedAt = this.caret();
    if (type === 'historyUndo' || type === 'historyRedo') {
      event.preventDefault();
      this.step(type === 'historyUndo');
      return;
    }
    const deleting = type === 'deleteContentBackward' || type === 'deleteContentForward';
    if (this.hosts.size && deleting) this.deleteChip(event, type === 'deleteContentBackward');
    if (event.defaultPrevented) return;
    if (type.startsWith('delete')) this.deleteWords(event);
    else if (this.hosts.size && type === 'insertText' && event.data !== null) {
      const range = this.live();
      const previous = range && range.start === range.end && this.adjacentChip(range.start, true);
      if (range && previous && !isMessageLink(previous.token) && needsSpace(event.data)) {
        event.preventDefault();
        this.replace(range, ` ${event.data}`);
      } else if (range && this.includesChip(range)) {
        // WebKit can leave a line break when replacing a non-editable selection.
        event.preventDefault();
        this.replace(range, event.data);
      }
    }
    if (event.defaultPrevented) return;
    const range = this.live();
    if (type === 'insertText' && event.data !== null && range && touchesHidden(this.doc(), range.start, range.end)) {
      event.preventDefault();
      this.replace(this.settled(range), event.data);
      return;
    }
    if (type === 'insertParagraph' || type === 'insertLineBreak') {
      event.preventDefault();
      this.insert('\n');
    } else if (type.startsWith('format')) {
      event.preventDefault();
    }
  }

  /** Deletes beside a hidden mark or across one. Elsewhere the browser does it. */
  private deleteWords(event: InputEvent) {
    const range = this.live();
    const doc = this.doc();
    if (!range || !doc.runs.some((run) => run.hidden)) return;
    let { start, end } = range;
    if (start === end) {
      if (event.inputType === 'deleteContentBackward' || event.inputType === 'deleteContentForward') {
        this.deleteLetter(event, event.inputType === 'deleteContentBackward');
        return;
      }
      const target = event.getTargetRanges?.()[0];
      if (!target) return;
      start = offsetAt(this.root, target.startContainer, target.startOffset);
      end = offsetAt(this.root, target.endContainer, target.endOffset);
    }
    const span = withMarks(doc, { start, end });
    if (start === end || !touchesHidden(doc, span.start, span.end)) return;
    event.preventDefault();
    this.replace(span, '');
  }

  /** The caret, when nothing is selected. */
  private caret(): number | null {
    const live = this.live();
    return live && live.start === live.end ? this.settled(live).start : null;
  }

  /**
   * Beside a hidden mark the browser types on the side that it prefers. An input method gives no
   * way to stop it, so the words move to the side of the caret afterwards.
   */
  private moveTyped(): MarkdownEdit | null {
    const { doc, text: old } = this.page;
    const at = this.typedAt;
    const text = this.read();
    const length = text.length - old.length;
    if (at === null || length <= 0 || !touchesHidden(doc, at, at)) return null;
    let head = 0;
    while (head < old.length && old[head] === text[head]) head++;
    if (text.startsWith(old.slice(0, at)) && text.slice(at + length) === old.slice(at)) head = at;
    if (text.slice(head + length) !== old.slice(head)) return null;
    const edit = editMarkdown(doc, at, at, text.slice(head, head + length));
    return edit.text === text ? null : edit;
  }

  private edited(inputType?: string, data?: string | null) {
    if (this.composing) return;
    this.placed = null;
    // WebKit and Chromium leave a filler <br> when the last character before
    // a chip is deleted. Authored newlines live in text nodes, not this break.
    let deletedAt: number | undefined;
    if (inputType?.startsWith('delete')) {
      for (const host of this.hosts.values()) {
        const before = host.previousSibling;
        const filler = isCaretStop(before) ? before.previousSibling : before;
        if (filler instanceof HTMLBRElement && filler.parentNode) {
          deletedAt = offsetAt(this.root, filler.parentNode, indexOf(filler));
          filler.remove();
        }
      }
    }
    const moved = this.moveTyped();
    this.typedAt = null;
    if (moved) {
      this.apply(moved);
      return;
    }
    this.normalize();
    if (deletedAt !== undefined) this.select(deletedAt, deletedAt);
    const live = this.live();
    if (live) this.saved = this.settled(live);
    // Deleting a line break leaves the native caret beside the stop after a chip. Browsers
    // draw it at the line start there.
    if (live && live.start === live.end && inputType?.startsWith('delete') && this.adjacentChip(live.start, true)) {
      this.select(live.start, live.start);
    }
    this.remember();
    this.latest.current.onEdit(this.root as ComposerEditorElement, undefined, inputType, data);
  }

  private focused(): boolean {
    return this.root.ownerDocument.activeElement === this.root;
  }

  private pattern(text: string): RegExp | null {
    if (!this.latest.current.session) return null;
    const { marks, catalog, slashCompleted } = this.latest.current;
    const tokens = marks.map((mark) => mark.token).filter(Boolean).map(escape);
    const command = leadingCommand(text, catalog);
    if (command?.name !== this.unfolded) this.unfolded = undefined;
    if (command && !this.unfolded && (slashCompleted || text.trimStart() !== command.name)) {
      tokens.push(`^\\s*(${escape(command.name)})(?=\\s|$)`);
    }
    return tokens.length ? new RegExp(tokens.join('|'), 'g') : null;
  }

  /**
   * Draws `text`: its chips, its Markdown and its lines. Only children that changed are
   * replaced, so the words under a finger or a selection stay the same nodes.
   */
  private render(text: string, caret = this.focused() ? this.live() : null) {
    const page = this.next(text);
    let isChanged = this.sync(page);
    this.page = page;
    if (this.setLines(page)) isChanged = this.sync(page) || isChanged;
    if (!caret) return;
    // The new text can hold a mark where the caret would stand.
    const settled = this.settled(caret);
    const isOwn = caret === this.saved;
    if (isOwn) this.saved = settled;
    if ((isChanged || isOwn) && this.focused()) this.place(settled);
  }

  /** The page of `text`, with the lines of the last page that this edit cannot have moved. */
  private next(text: string): Page {
    const old = this.page;
    const pattern = this.pattern(text);
    const doc = readMarkdown(text, pattern);
    const pieces = piecesOfText(doc, pattern, this.latest.current.session);
    const language = textLanguage(text) ?? '';
    if (language !== this.root.lang) {
      // Another language splits its words at other places.
      this.root.lang = language;
      return { text, pieces, doc, fixes: [], starts: [], unread: { start: 0, end: text.length } };
    }
    const [head, tail] = common(old.pieces, pieces);
    const shift = text.length - old.text.length;
    if (!shift && head === text.length) return { ...old, doc, pieces, unread: null };
    // A line break moves only when the word below it changes. Below the edit, whole
    // paragraphs move together with their lines.
    const paragraph = old.text.indexOf('\n', old.text.length - tail);
    const isAbove = (next: number) => next <= head && /^\S+\s/.test(text.slice(next, head));
    const isBelow = (start: number) => paragraph >= 0 && start > paragraph;
    const fixes = old.fixes.flatMap((fix): LineFix[] => {
      if (isAbove(fix.next)) return [fix];
      if (!isBelow(fix.start)) return [];
      return [{ ...fix, start: fix.start + shift, next: fix.next + shift }];
    });
    const starts = old.starts.flatMap((start) =>
      isAbove(start) || start === 0 ? [start] : isBelow(start) ? [start + shift] : []);
    return { text, pieces, doc, fixes, starts, unread: { start: head, end: text.length - tail } };
  }

  /** Replaces the children that differ from `page`. True when there were any. */
  private sync(page: Page): boolean {
    const items = itemsOf(withLines(page.pieces, page.fixes), page.doc);
    const hosts = new Map<string, HTMLElement>();
    for (const { mark, key } of page.pieces) {
      if (mark !== undefined && key) hosts.set(key, this.hosts.get(key) ?? this.chipHost(mark, key));
    }
    this.hosts = hosts;
    const isChanged = this.fill(this.root, items);
    if (isChanged) this.placed = null;
    this.syncChips();
    return isChanged;
  }

  /** Makes the children of `parent` stand for `items`. True when they did not. */
  private fill(parent: HTMLElement, items: readonly Item[]): boolean {
    const old = [...parent.childNodes];
    const shapes = old.map((node) => this.shapeOf(node));
    const wanted = items.map(shapeOfItem);
    if (shapes.length === wanted.length && shapes.every((shape, index) => shape === wanted[index])) return false;
    let head = 0;
    while (head < Math.min(shapes.length, wanted.length) && shapes[head] === wanted[head]) head++;
    let tail = 0;
    while (tail < Math.min(shapes.length, wanted.length) - head && shapes[shapes.length - 1 - tail] === wanted[wanted.length - 1 - tail]) tail++;
    const spare = old.slice(head, old.length - tail).filter(isBlockOf);
    const nodes = items.map((item, index): ChildNode => {
      if (index < head) return old[index];
      if (index >= items.length - tail) return old[old.length - (items.length - index)];
      if ('items' in item) {
        // A block that only got other words stays, so its words keep their nodes.
        const at = spare.findIndex((node) => node.dataset.block === item.block);
        const block = at < 0 ? blockOf(item, this.root.ownerDocument) : spare.splice(at, 1)[0];
        this.fill(block, item.items);
        return block;
      }
      const host = item.key ? this.hosts.get(item.key) : undefined;
      if (!host) return nodeOf(item, this.root.ownerDocument);
      if (item.joint) host.dataset.joint = item.joint;
      else delete host.dataset.joint;
      return host;
    });
    // A chip can already stand in another block.
    for (const node of old) if (node.parentNode === parent && !nodes.includes(node)) node.remove();
    nodes.forEach((node, index) => {
      if (parent.childNodes[index] !== node) parent.insertBefore(node, parent.childNodes[index] ?? null);
    });
    return true;
  }

  private chipHost(token: string, key: string): HTMLElement {
    const host = chipHost(this.root.ownerDocument, token, key);
    this.chipWatch.observe(host, { childList: true, characterData: true, subtree: true });
    return host;
  }

  private shapeOf(node: ChildNode): string {
    if (node instanceof Text) return `t${node.data}`;
    if (isCaretStop(node) && node.textContent === (isChip(node.nextSibling) ? '' : caretAnchor)) return 's';
    if (isBlockOf(node)) return `k${node.dataset.block}[${[...node.childNodes].map((child) => this.shapeOf(child)).join('\u0001')}]`;
    if (isMarkOf(node)) return node.childNodes.length ? '?' : `h${node.dataset.source}`;
    if (node instanceof HTMLElement && node.dataset.mark !== undefined && this.hosts.get(node.dataset.key ?? '') === node) {
      return `m${node.dataset.key}\u0000${node.dataset.joint ?? ''}`;
    }
    if (isRun(node) && node.childNodes.length === 1 && node.firstChild instanceof Text) {
      return `r${node.dataset.run}\u0000${node.firstChild.data}`;
    }
    // Markup the browser or a paste put here is no shape, so it is replaced.
    return node instanceof HTMLBRElement && node === node.parentNode?.lastChild ? 'b' : '?';
  }

  /** Reads the lines that this edit can have moved, and notes the ones to set. True when it found any. */
  private setLines(page: Page): boolean {
    this.width = this.root.clientWidth;
    const { text, unread } = page;
    // A hidden box has no lines to read.
    if (!this.width || !text || !unread) return false;
    const flow = this.flow(page);
    const chips = chipSpans(page.pieces);
    const found: LineFix[] = [];
    const starts = new Set(page.starts);
    const isCode = (at: number) => page.doc.blocks.some(({ kind, start, end }) =>
      (kind === 'code' || kind === 'table') && start <= at && at < end);
    for (let from = 0; from <= unread.end; ) {
      const stop = text.indexOf('\n', from);
      const to = stop < 0 ? text.length : stop;
      if (to >= unread.start && !isCode(from)) {
        const { part, source } = flow(Math.max(from, ...page.starts.filter((start) => start > from && start < to)), to);
        if (isWrapped(part)) {
          const lines = proseLines(part, isOwnLine(page.doc, from, to));
          if (!lines) starts.add(source(resumePoint(part)));
          for (const line of lines ?? []) {
            starts.add(source(line.start));
            const fix = fixOf(line, source, chips);
            if (fix) found.push(fix);
          }
        }
      }
      from = to + 1;
    }
    page.starts = [...starts].sort((a, b) => a - b);
    if (!found.length) return false;
    page.fixes = page.fixes.concat(found).sort((a, b) => a.start - b.start);
    return true;
  }

  /** The words of the box as `prose-lines` reads them, for any part of it, and where each stands in the source. */
  private flow(page: Page): (from: number, to: number) => { part: ProseFlow; source: (offset: number) => number } {
    const parts: { start: number; end: number; node: Text | HTMLElement; block: HTMLElement; isAtomic: boolean }[] = [];
    for (const { node, start, end } of leavesOf(this.root)) {
      const leaf = node instanceof Text ? node : isRun(node) ? node.firstChild : node;
      if (end === start || isMarkOf(node) || !(leaf instanceof Text || leaf instanceof HTMLElement)) continue;
      const isAtomic = isChip(node) || (isRun(node) && node.dataset.box !== undefined);
      parts.push({ start, end, node: leaf, block: isBlockOf(node.parentNode) ? node.parentNode : this.root, isAtomic });
    }
    const range = this.root.ownerDocument.createRange();
    return (from, to) => {
      // Offsets in the visible words: `at` is where a part starts in them.
      let length = 0;
      const seen = parts.filter((part) => part.end > from && part.start < to).map((part) => {
        const start = Math.max(from, part.start);
        const end = Math.min(to, part.end);
        const at = length;
        length += end - start;
        return { ...part, start, end, skip: start - part.start, at };
      });
      const text = seen.map(({ start, end }) => page.text.slice(start, end)).join('');
      const atomic = seen.filter((part) => part.isAtomic).map(({ at, start, end }) => [at, at + end - start] as const);
      const within = (start: number, end: number) => seen.filter((part) => part.at < end && part.at + part.end - part.start > start);
      return {
        source: (offset) => {
          const part = seen.find(({ at, start, end }) => offset < at + end - start) ?? seen.at(-1);
          return part ? part.start + offset - part.at : from;
        },
        part: {
          element: seen[0]?.block ?? this.root,
          text,
          measured: measuredText(text, atomic),
          atomic,
          rects: (start, end) => within(start, end).flatMap(({ node, at, skip, ...part }) => {
            if (node instanceof Text) {
              range.setStart(node, skip + Math.max(0, start - at));
              range.setEnd(node, skip + Math.min(part.end - part.start, end - at));
            }
            return [...(node instanceof Text ? range : node).getClientRects()].filter((rect) => rect.height > 0);
          }),
          owner: (offset) => {
            const node = within(offset, offset + 1)[0]?.node;
            return (node instanceof Text ? node.parentElement : node) ?? this.root;
          },
        },
      };
    };
  }

  private syncChips() {
    // Leave one space for the caret without adding whitespace to the message.
    for (const host of this.hosts.values()) {
      host.classList.toggle('pr-(--layout-character)', !/^[ \t.,!?;:…)}\]]/.test(wordsAfter(host)));
    }
    const keys = [...this.hosts.keys()].join('\n');
    if (keys === this.chipKeys) return;
    this.chipKeys = keys;
    this.latest.current.setChips(
      [...this.hosts].map(([key, host]) => ({ key, token: host.dataset.mark ?? '', host })),
    );
  }

  /** The selection in text offsets, when it is in this box. */
  private live(): Span | null {
    const selection = this.root.ownerDocument.getSelection();
    if (!selection?.rangeCount) return null;
    const range = selection.getRangeAt(0);
    if (!this.root.contains(range.startContainer) || !this.root.contains(range.endContainer)) return null;
    if (this.placed && pointsOf(selection).every((point, index) => point === this.placed?.points[index])) return { ...this.placed.span };
    return {
      start: offsetAt(this.root, range.startContainer, range.startOffset),
      end: offsetAt(this.root, range.endContainer, range.endOffset),
    };
  }

  private place(span: Span) {
    const selection = this.root.ownerDocument.getSelection();
    if (!selection) return;
    const [startNode, startOffset] = pointAt(this.root, span.start);
    const [endNode, endOffset] = pointAt(this.root, span.end);
    try {
      selection.setBaseAndExtent(startNode, startOffset, endNode, endOffset);
      this.placed = null;
      const seen = this.live() ?? span;
      const { runs } = this.page.doc;
      /** The wanted offset, when only marks stand between it and what the page shows. */
      const side = (wanted: number, shown: number) =>
        runsWithin(runs, Math.min(wanted, shown), Math.max(wanted, shown)).every((run) => run.hidden) ? wanted : shown;
      this.placed = { points: pointsOf(selection), span: { start: side(span.start, seen.start), end: side(span.end, seen.end) } };
    } catch {
      // A point that moved under a rebuild: the caret stays where the browser put it.
    }
  }
}

// iOS draws its own selection band from the first caret of each line. The caret before a chip
// that opens a wrapped line sits at the end of the line above, so the band misses that chip.
const nativeBand = typeof CSS !== 'undefined' && CSS.supports('-webkit-touch-callout', 'none');

/** True when the chip opens a line that wrapped, not one after a line break. */
function wrapStart(host: HTMLElement): boolean {
  const before = host.previousSibling;
  if (!before || (before.textContent ?? '').endsWith('\n')) return false;
  const range = host.ownerDocument.createRange();
  range.selectNode(before);
  const rects = range.getClientRects();
  const last = rects[rects.length - 1];
  return !!last && last.bottom <= host.getBoundingClientRect().top + 1;
}

/** How far a press moves before it is a drag, in CSS pixels. */
const DRAG_START_PX = 4;

function chipHost(document: Document, token: string, key: string): HTMLElement {
  const host = document.createElement('span');
  host.contentEditable = 'false';
  host.dataset.mark = token;
  host.dataset.key = key;
  // Inline, so a selected chip paints the band the selection paints behind text: the font's box,
  // or the line box when the line is taller (padding on an inline never moves the lines).
  // iOS ignores ::selection in an editor and draws its own band under the line: there a selected
  // chip only drops its background, so that one band shows through, and paints the band itself
  // where iOS leaves it out (data-bare, styled in index.css).
  host.className = [
    'select-none py-(--layout-composer-line) data-[selected]:**:bg-transparent',
    'not-supports-[-webkit-touch-callout:none]:data-[selected]:bg-primary',
    'not-supports-[-webkit-touch-callout:none]:data-[selected]:text-primary-foreground',
    'not-supports-[-webkit-touch-callout:none]:data-[selected]:**:text-inherit',
  ].join(' ');
  return host;
}

/** `span`, or the whole text when it holds everything that shows. A mark without words would stay unseen. */
function withMarks({ text, runs }: MarkdownDoc, span: Span): Span {
  const isAll = span.start < span.end && runs.every((run) => run.hidden || (run.start >= span.start && run.end <= span.end));
  return isAll ? { start: 0, end: text.length } : span;
}

/** The ends of a selection, to tell whether it is still the same. */
function pointsOf({ anchorNode, anchorOffset, focusNode, focusOffset }: Selection) {
  return [anchorNode, anchorOffset, focusNode, focusOffset] as const;
}

/** The words and chips of the box in reading order, also inside its blocks, with their source offsets. */
function* leavesOf(root: HTMLElement): Generator<{ node: ChildNode; start: number; end: number }> {
  let at = 0;
  const walk = function* (parent: HTMLElement): ReturnType<typeof leavesOf> {
    for (const [index, node] of parent.childNodes.entries()) {
      if (isBlockOf(node)) {
        yield* walk(node);
        continue;
      }
      const start = at;
      at += pieceOf(node, index, root).length;
      yield { node, start, end: at };
    }
  };
  yield* walk(root);
}

/** The visible text right after `chip`. */
function wordsAfter(chip: HTMLElement): string {
  let next = chip.nextSibling;
  while (isMarkOf(next)) next = next.nextSibling;
  return next?.textContent ?? '';
}

/** The text of the first `count` children of `parent`. */
function piecesOf(parent: Node, count: number, root: Node): string {
  let text = '';
  const nodes = parent.childNodes;
  for (let index = 0; index < count; index++) text += pieceOf(nodes[index], index, root);
  return text;
}

function pieceOf(node: Node, index: number, root: Node): string {
  if (node.nodeType === Node.TEXT_NODE) return editableText(node, (node as Text).data);
  if (!(node instanceof HTMLElement)) return '';
  if (node.dataset.mark !== undefined) return node.dataset.mark;
  if (node.dataset.source !== undefined) return node.dataset.source + piecesOf(node, node.childNodes.length, root);
  if (node instanceof HTMLBRElement) {
    // The last break of the box or of a line block only holds the line open.
    return node === node.parentNode?.lastChild && (node.parentNode === root || isBlock(node.parentNode) || isBlockOf(node.parentNode)) ? '' : '\n';
  }
  const inner = piecesOf(node, node.childNodes.length, root);
  return isBlock(node) && index > 0 ? `\n${inner}` : inner;
}

function isBlock(node: Node | null): boolean {
  return node instanceof HTMLDivElement || node instanceof HTMLParagraphElement;
}

/** The text offset of a DOM point in `root`. A point inside a chip counts as after it. */
function offsetAt(root: HTMLElement, node: Node, offset: number): number {
  const element = node instanceof HTMLElement ? node : node.parentElement;
  const chip = element?.closest<HTMLElement>('[data-mark]');
  if (chip && root.contains(chip) && chip.parentNode) {
    node = chip.parentNode;
    offset = indexOf(chip) + 1;
  }
  let length = node.nodeType === Node.TEXT_NODE
    ? editableText(node, (node as Text).data.slice(0, offset)).length
    : piecesOf(node, offset, root).length;
  for (let child = node; child !== root && child.parentNode; child = child.parentNode) {
    const index = indexOf(child);
    length += piecesOf(child.parentNode, index, root).length;
    if (isBlock(child) && index > 0) length += 1;
  }
  return length;
}

/** The DOM point of a text offset in a rebuilt box. An offset inside a marker snaps to its nearer side. */
function pointAt(root: HTMLElement, offset: number): [Node, number] {
  const leaves = [...leavesOf(root)];
  for (const [order, { node, start, end }] of leaves.entries()) {
    const gap = (after = 0): [Node, number] => [node.parentNode ?? root, indexOf(node) + after];
    const next = leaves[order + 1]?.node;
    const text = isRun(node) ? node.firstChild : node;
    if (isMarkOf(node)) {
      if (offset <= start) return gap();
      // Inside a mark is after it.
      if (offset < end) offset = end;
    } else if (text instanceof Text) {
      const isEnd = offset === end;
      if (isEnd && isCaretStop(node.nextSibling)) return [node.nextSibling, 0];
      // After a line break, or the space that ends a set line, the caret is on the next line.
      const isLineEnd = isEnd && (text.data.endsWith('\n') || (isRun(node) && !!node.dataset.joint?.endsWith('\n'))) &&
        (next instanceof Text || isRun(next) || isMarkOf(next));
      if (offset <= end && !isLineEnd) return [text, offset - start];
    } else if (offset <= start) {
      if (isCaretStop(node) && node.firstChild instanceof Text && node.firstChild.data.startsWith(caretAnchor)) {
        return [node.firstChild, 1];
      }
      return isCaretStop(node) ? [node, 0] : gap();
    } else if (offset < end) {
      return gap(offset - start < (end - start) / 2 ? 0 : 1);
    }
  }
  const last = leaves.at(-1)?.node;
  if (!last?.parentNode) return [root, 0];
  return [last.parentNode, indexOf(last) + (last instanceof HTMLBRElement ? 0 : 1)];
}

function indexOf(node: Node): number {
  return Array.prototype.indexOf.call(node.parentNode?.childNodes ?? [], node);
}

/** A child of the box as one string, to compare with the child that is there. */
function shapeOfItem(item: Item): string {
  if ('items' in item) return `k${item.block}[${item.items.map(shapeOfItem).join('\u0001')}]`;
  if (item.isBreak) return 'b';
  if (item.stop) return 's';
  if (item.hidden) return `h${item.text}`;
  if (item.mark !== undefined) return `m${item.key}\u0000${item.joint ?? ''}`;
  const run = runKey(item);
  return run ? `r${run}\u0000${item.text}` : `t${item.text}`;
}

/** Everything that decides how a run looks. Empty for plain text, which needs no element. */
function runKey({ look, tracking, joint }: Piece): string {
  return look || tracking || joint ? [look, tracking, joint].join('|') : '';
}

function nodeOf(piece: Piece, document: Document): ChildNode {
  if (piece.isBreak) return document.createElement('br');
  if (piece.stop) {
    const stop = document.createElement('span');
    stop.dataset.caretStop = '';
    // Overlay the trailing space on the chip's reserved padding so they wrap together.
    if (piece.text) stop.className = '-ml-(--layout-character)';
    stop.textContent = piece.text;
    return stop;
  }
  if (piece.hidden) {
    const mark = document.createElement('span');
    mark.dataset.source = piece.text;
    return mark;
  }
  const key = runKey(piece);
  if (!key) return document.createTextNode(piece.text);
  const run = document.createElement(piece.isBox ? 'code' : 'span');
  run.dataset.run = key;
  if (piece.isBox) run.dataset.box = '';
  run.className = piece.look ?? '';
  if (piece.joint) run.dataset.joint = piece.joint;
  const spacing = piece.tracking ? `${piece.tracking}px` : '';
  if (spacing) run.style.letterSpacing = spacing;
  run.textContent = piece.text;
  return run;
}

/** A new empty block. Its key holds everything that decides how it looks. */
function blockOf({ block, look, marker, column, isDone }: BlockItem, document: Document): HTMLElement {
  const host = document.createElement('span');
  host.dataset.block = block;
  host.className = look;
  if (isDone !== undefined) host.dataset.task = isDone ? 'done' : 'open';
  else if (marker) host.dataset.marker = marker;
  if (marker) host.style.setProperty('--marker-column', column ? `${column}ch` : 'var(--layout-marker)');
  return host;
}

/** The pieces of a page inside their blocks, with a line break where a line would be empty. */
function itemsOf(pieces: readonly Piece[], { text, blocks, wraps }: MarkdownDoc): Item[] {
  const root: Item[] = [];
  const open: { end: number; items: Item[] }[] = [];
  let next = 0;
  const close = () => {
    const block = open.pop();
    if (block && needsBreak(block.items)) block.items.push(LINE_BREAK);
  };
  for (const piece of pieces) {
    while (open.length && piece.start >= open[open.length - 1].end) close();
    for (; next < blocks.length && blocks[next].start <= piece.start; next++) {
      const { start: _, end, ...block } = blocks[next];
      const item: BlockItem = { look: blockLook(block.kind), ...block, block: Object.values(block).join('|'), items: [] };
      (open.at(-1)?.items ?? root).push(item);
      open.push({ end, items: item.items });
    }
    (open.at(-1)?.items ?? root).push(piece);
  }
  while (open.length) close();
  // The caret below closed code needs a line there.
  const isBelowCode = wraps.some((wrap) => wrap.mark === 'fence' && wrap.to < wrap.end && wrap.end === text.length);
  const isBelowBlock = pieces.at(-1)?.hidden === 'end' || isBelowCode;
  if (isBelowBlock || (text && !('items' in root[root.length - 1]) && needsBreak(root))) root.push(LINE_BREAK);
  return root;
}

const LINE_BREAK: Piece = { start: 0, text: '', isBreak: true };

/** Whether the last line of `items` shows nothing, so that only a break gives it a height. */
function needsBreak(items: readonly Item[]): boolean {
  const last = items.filter((item) => 'items' in item || !item.hidden).at(-1);
  return !last || (!('items' in last) && !last.stop && last.mark === undefined && last.text.endsWith('\n'));
}

/** Where the chips of `pieces` stand in the text. */
function chipSpans(pieces: readonly Piece[]): Span[] {
  return pieces.flatMap(({ mark, start, text }) => (mark === undefined ? [] : [{ start, end: start + text.length }]));
}

/** `pieces` cut at the ends of the lines that `fixes` sets. */
function withLines(pieces: readonly Piece[], fixes: readonly LineFix[]): Piece[] {
  if (!fixes.length) return [...pieces];
  return pieces.flatMap((piece): Piece[] => {
    if (piece.stop || piece.hidden) return [piece];
    let at = piece.start;
    const end = at + piece.text.length;
    if (piece.mark !== undefined) return [{ ...piece, joint: fixes.find((fix) => fix.next === end)?.joint }];
    const cuts = fixes.flatMap((fix) => (fix.tracking ? [fix.start, fix.next] : [fix.next])).filter((cut) => cut > at && cut < end);
    return [...cuts.sort((a, b) => a - b), end].map((stop): Piece => {
      const start = at;
      at = stop;
      return {
        ...piece,
        start,
        text: piece.text.slice(start - piece.start, stop - piece.start),
        joint: fixes.find((fix) => fix.next === stop)?.joint,
        tracking: fixes.find((fix) => fix.tracking && fix.start <= start && fix.next >= stop)?.tracking,
      };
    });
  });
}

/** How many characters of two pages are the same, with the same look, from the start and from the end. */
function common(old: readonly Piece[], now: readonly Piece[]): [head: number, tail: number] {
  const isSame = (a: Piece, b: Piece) => a.look === b.look && a.mark === b.mark && a.stop === b.stop && a.hidden === b.hidden && a.block === b.block;
  const width = (piece: Piece) => (piece.stop ? 0 : piece.text.length);
  const walk = (a: readonly Piece[], b: readonly Piece[], isBack: boolean) => {
    let length = 0;
    for (let index = 0; index < Math.min(a.length, b.length); index++) {
      const [left, right] = isBack ? [a[a.length - 1 - index], b[b.length - 1 - index]] : [a[index], b[index]];
      if (!isSame(left, right)) break;
      if (left.text === right.text) {
        length += width(left);
        continue;
      }
      if (left.mark !== undefined || left.stop || left.hidden) break;
      const letter = (text: string, at: number) => text[isBack ? text.length - 1 - at : at];
      let at = 0;
      while (at < Math.min(left.text.length, right.text.length) && letter(left.text, at) === letter(right.text, at)) at++;
      return length + at;
    }
    return length;
  };
  const total = (pieces: readonly Piece[]) => pieces.reduce((sum, piece) => sum + width(piece), 0);
  const head = walk(old, now, false);
  return [head, Math.min(walk(old, now, true), total(old) - head, total(now) - head)];
}

// Give the iOS caret a character with width instead of a zero-width stop.
// Only a stop after a chip that ends a line owns this space; editableText keeps it out of the draft.
const caretAnchor = '\u00a0';

function editableText(node: Node, data: string): string {
  return isCaretStop(node.parentNode) && node === node.parentNode.firstChild && data.startsWith(caretAnchor)
    ? data.slice(1) : data;
}

function isCaretStop(node: Node | null): node is HTMLSpanElement {
  return node instanceof HTMLSpanElement && node.dataset.caretStop !== undefined;
}

/** A mark that does not show, such as `**`. */
function isMarkOf(node: Node | null | undefined): node is HTMLElement {
  return node instanceof HTMLElement && node.dataset.source !== undefined;
}

/** A block of its own, such as a list item. */
function isBlockOf(node: Node | null | undefined): node is HTMLElement {
  return node instanceof HTMLElement && node.dataset.block !== undefined;
}

function isChip(node: Node | null): boolean {
  return node instanceof HTMLElement && node.dataset.mark !== undefined;
}

/** A child of the box: words, a chip or a mark, or a block that holds some. */
type Item = Piece | BlockItem;

type BlockItem = { block: string; look: string; marker?: string; column?: number; isDone?: boolean; items: Item[] };

/** Words, a chip or a mark. */
type Piece = {
  /** Where it stands in the source. A place for the caret stands where its chip does. */
  start: number;
  text: string;
  /** The marker that a chip stands for. */
  mark?: string;
  /** Tells equal chips apart. */
  key?: string;
  /** A Markdown mark that does not show. */
  hidden?: HiddenKind;
  /** The kind of its innermost block. */
  block?: MarkdownBlock['kind'];
  /** An empty place for the caret beside a chip. */
  stop?: boolean;
  /** The line break that holds an empty last line open. */
  isBreak?: boolean;
  /** The classes of a Markdown run. */
  look?: string;
  /** Inline code, which breaks like one word. */
  isBox?: boolean;
} & Partial<Pick<LineFix, 'tracking' | 'joint'>>;

/** What a line of visible words needs in the source, or null when it reads well as it is. */
function fixOf(
  { start: first, end: last, separator, hyphen, ragged, tracking }: ProseLine, source: (offset: number) => number, chips: readonly Span[],
): LineFix | null {
  if (!ragged && !tracking) return null;
  // The letters of a chip cannot move, so the gaps beside it would stay too wide.
  const start = source(first);
  const next = source(last + separator.length - 1) + 1;
  const isRagged = ragged || chips.some((chip) => chip.start < next && chip.end > start);
  const joint = separator ? (isRagged ? '\n' : '') : hyphen ? (isRagged ? '-\n' : '-') : isRagged ? '\n' : '\u200b';
  return { start, next, joint, tracking: isRagged ? 0 : tracking };
}

/** Whether the text of `flow` takes more than one line. */
function isWrapped({ text, rects }: ProseFlow): boolean {
  const end = text.trimEnd().length;
  const first = end ? rects(0, 1)[0] : undefined;
  const last = end ? rects(end - 1, end).at(-1) : undefined;
  return !!first && !!last && last.top > first.bottom - 1;
}

/** A stretch of text with a look of its own. */
function isRun(node: Node | null | undefined): node is HTMLElement {
  return node instanceof HTMLElement && node.dataset.run !== undefined;
}

function needsSpace(text: string) {
  return !/^[\s.,!?;:…)}\]]/.test(text);
}

/** Whether a line keeps its own gaps: its author set them, or it is a heading. */
function isOwnLine({ text, runs }: MarkdownDoc, start: number, end: number): boolean {
  const words = runsWithin(runs, start, end).filter((run) => !run.hidden);
  return isLiteralLine(words.map((run) => text.slice(run.start, run.end)).join('')) ||
    words.some(({ marks }) => marks.some((mark) => mark.startsWith('heading')));
}

/** Keep the common keystroke path free of URL parsing. */
function* markers(doc: MarkdownDoc, pattern: RegExp | null) {
  const { text } = doc;
  const parts = text.includes(':') || text.includes(SESSION_ID_MARKER_PREFIX) ? sourceLinks(doc) : [text];
  let offset = 0;
  for (const part of parts) {
    const value = typeof part === 'string' ? part : part.url;
    if (typeof part !== 'string') {
      yield { at: offset, token: value };
    } else if (pattern) {
      for (const match of value.matchAll(pattern)) {
        // Only the first text run can start a command. Leave its indentation editable.
        if (match[1] && offset) continue;
        const token = match[1] ?? match[0];
        yield { at: offset + match.index + match[0].length - token.length, token };
      }
    }
    offset += value.length;
  }
}

/** A text as the box draws it: chips where `pattern` finds a marker, the rest by its Markdown. */
function piecesOfText(doc: MarkdownDoc, pattern: RegExp | null, session: boolean): Piece[] {
  const { text, runs, blocks } = doc;
  const pieces: Piece[] = [];
  const code = blocks.filter((block) => block.kind === 'code');
  const write = (from: number, to: number) => {
    for (const { start, end, marks, hidden } of runsWithin(runs, from, to)) {
      const words = text.slice(start, end);
      const block = blocks.filter((other) => other.start <= start && start < other.end).at(-1)?.kind;
      const language = block === 'code' && !hidden ? code.filter((other) => other.start <= start).at(-1)?.language : undefined;
      if (!language) {
        pieces.push({ start, text: words, hidden, block, look: runLook(marks) || undefined, isBox: marks.includes('code') || undefined });
        continue;
      }
      let at = start;
      for (const { text: part, className } of highlightSegments(words, language)) {
        pieces.push({ start: at, text: part, block, look: className === CODE_DEFAULT_CLASS ? undefined : className });
        at += part.length;
      }
    }
  };
  const seen = new Map<string, number>();
  let offset = 0;
  for (const { at, token } of session ? markers(doc, pattern) : []) {
    if (at > offset) write(offset, at);
    // Browsers can skip a chip at a line start or beside another chip without an editable stop.
    const before = pieces.at(-1);
    if (at === offset || text[at - 1] === '\n' || before?.hidden) pieces.push({ start: at, text: '', stop: true });
    const count = (seen.get(token) ?? 0) + 1;
    seen.set(token, count);
    pieces.push({ start: at, text: token, mark: token, key: `${token}#${count}` });
    offset = at + token.length;
    // Browsers draw the caret at the line start or not at all between a chip and a line break.
    const after = runs.find((run) => run.end > offset);
    if (text[offset] === '\n' || (offset < text.length && after?.hidden && !runs.some((run) => !run.hidden && run.end > offset))) {
      pieces.push({ start: at, text: caretAnchor, stop: true });
    }
  }
  if (offset < text.length) write(offset, text.length);
  // WebKit can type before a trailing chip when the selection ends on the editor itself.
  else if (offset > 0) pieces.push({ start: pieces[pieces.length - 1].start, text: caretAnchor, stop: true });
  return pieces;
}

function clamp(value: number, length: number): number {
  return Math.max(0, Math.min(Number.isFinite(value) ? value : length, length));
}

function escape(text: string): string {
  return text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
}
