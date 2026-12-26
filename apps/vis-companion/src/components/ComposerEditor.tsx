import {
  useContext,
  useLayoutEffect,
  useRef,
  useState,
  type ClipboardEvent as ReactClipboardEvent,
  type FocusEvent as ReactFocusEvent,
  type KeyboardEvent as ReactKeyboardEvent,
  type RefObject,
} from 'react';
import { createPortal } from 'react-dom';

import { isMessageLink, messageLinkParts } from '../lib/message-links';
import { SESSION_ID_MARKER_PREFIX } from '../lib/session-id';
import { pastedPageTitle } from '../lib/page-titles';
import { useOpenPath } from '../lib/open-path';
import { LinkedText } from './linked-text';
import { ImageViewer } from './ImageViewer';
import { commandFor, leadingCommand, SlashCatalog } from './slash-catalog';
import { CommandChip } from './CommandChip';
import type { SlashCommand } from '../lib/types';
import { MarkChip, type ComposerMark, type ComposerMarkCommands } from './ComposerMarks';

/**
 * The composer field as the screen reads it: the text and caret of a textarea on an
 * editable box. A marker is one string in `value` and one chip in the box.
 */
export interface ComposerEditorElement extends HTMLDivElement {
  value: string;
  readonly textLength: number;
  selectionStart: number;
  selectionEnd: number;
  setSelectionRange(start: number, end: number): void;
  readonly disabled: boolean;
}

type Span = { start: number; end: number };

/** What the box holds, in order: text, caret stops, chips and the closing line break. */
type Shape = string[];

/**
 * The message box. A textarea cannot draw a chip inside its text, so this is an editable
 * box whose markers are chips the caret steps over. Its text is a plain string with the
 * markers in it, so the screen, the drafts and the wire still see `[IMAGE #1]`.
 */
export function ComposerEditor({
  editorRef,
  marks,
  slashCompleted = false,
  commands,
  disabled,
  placeholder,
  className,
  onEdit,
  onCaret,
  onKeyDown,
  onPaste,
  onCopy,
  onFocus,
  ...aria
}: {
  editorRef: RefObject<ComposerEditorElement | null>;
  marks: ComposerMark[];
  slashCompleted?: boolean;
  commands: ComposerMarkCommands;
  disabled: boolean;
  placeholder: string;
  className: string;
  /** The person changed the text. */
  onEdit: (editor: ComposerEditorElement, deletedText?: string) => void;
  /** The caret or the selection moved. */
  onCaret: (editor: ComposerEditorElement) => void;
  onKeyDown: (event: ReactKeyboardEvent<ComposerEditorElement>) => void;
  /** Runs first; the box inserts plain text unless it prevents the default. */
  onPaste: (event: ReactClipboardEvent<ComposerEditorElement>) => void;
  /** Runs first for copy and cut; the box copies its text unless it prevents the default. */
  onCopy: (event: ReactClipboardEvent<ComposerEditorElement>) => void;
  onFocus: (event: ReactFocusEvent<ComposerEditorElement>) => void;
  'aria-label': string;
  'aria-controls'?: string;
  'aria-autocomplete'?: 'list';
  'aria-haspopup'?: 'listbox';
}) {
  const openPath = useOpenPath();
  const [chips, setChips] = useState<ChipHost[]>([]);
  const [viewing, setViewing] = useState<string | null>(null);
  const boxRef = useRef<Box | null>(null);
  const catalog = useContext(SlashCatalog);
  const latest = useRef({ marks, catalog, slashCompleted, onEdit, onCaret, setChips });
  // First of the layout effects: the box reads the newest marks and handlers.
  useLayoutEffect(() => {
    latest.current = { marks, catalog, slashCompleted, onEdit, onCaret, setChips };
  });
  const markKey = marks.map((mark) => mark.token).join('\n');

  useLayoutEffect(() => {
    const element = editorRef.current;
    if (!element) return;
    const box = new Box(element, latest);
    boxRef.current = box;
    return () => {
      box.dispose();
      boxRef.current = null;
    };
  }, [editorRef]);

  // A marker typed before its chip is known turns into the chip once it is.
  useLayoutEffect(() => {
    boxRef.current?.normalize();
  }, [markKey, catalog, slashCompleted]);

  // The portal gives the chip its width after selection placement. Reveal a new
  // last row once, not on selection changes or renders during a finger scroll.
  useLayoutEffect(() => {
    const last = chips.at(-1);
    const editor = editorRef.current;
    if (!last || !editor || editor.ownerDocument.activeElement !== editor) return;
    const stop = editor.lastChild;
    if (!isCaretStop(stop) || stop.previousSibling !== last.host) return;
    const selection = editor.ownerDocument.getSelection();
    if (!selection?.isCollapsed || !stop.contains(selection.anchorNode)) return;
    editor.scrollTop = editor.scrollHeight;
    // WebKit can paint the caret at the empty host's old position after a wrap.
    if (stop.firstChild instanceof Text && stop.firstChild.data === caretAnchor) {
      selection.collapse(stop.firstChild, caretAnchor.length);
    }
  }, [chips, editorRef]);

  const byToken = new Map(marks.map((mark) => [mark.token, mark]));
  const viewed = viewing ? byToken.get(viewing) : undefined;
  return (
    <>
      <div
        ref={editorRef as RefObject<HTMLDivElement | null>}
        role="textbox"
        aria-multiline="true"
        enterKeyHint="enter"
        aria-disabled={disabled || undefined}
        aria-placeholder={placeholder}
        data-placeholder={placeholder}
        contentEditable={!disabled}
        // WebKit also disables smart quotes and dashes when spellcheck is off.
        spellCheck={false}
        autoCorrect="off"
        autoCapitalize="none"
        tabIndex={disabled ? -1 : 0}
        className={`${className} caret-primary`}
        onKeyDown={onKeyDown}
        onFocus={onFocus}
        onPaste={(event) => {
          onPaste(asEditor(event));
          if (event.defaultPrevented) return;
          event.preventDefault();
          const text = event.clipboardData.getData('text/plain').replace(/\r\n?/g, '\n');
          if (text) {
            pastedPageTitle(text, event.clipboardData);
            boxRef.current?.paste(text);
          }
        }}
        onCopy={(event) => {
          onCopy(asEditor(event));
          if (!event.defaultPrevented) boxRef.current?.copy(event.clipboardData, false) && event.preventDefault();
        }}
        onCut={(event) => {
          onCopy(asEditor(event));
          if (!event.defaultPrevented) boxRef.current?.copy(event.clipboardData, true) && event.preventDefault();
        }}
        {...aria}
      />
      {chips.map((chip) => {
        const command = chip.token.startsWith('/') && commandFor(chip.token, catalog);
        if (command) return createPortal(<CommandChip command={command} editing />, chip.host, chip.key);
        const mark = byToken.get(chip.token);
        return mark
          ? createPortal(
              <MarkChip mark={mark} commands={commands} onView={() => setViewing(mark.token)} />,
              chip.host,
              chip.key,
            )
          : createPortal(<LinkedText text={chip.token} openPath={openPath} />, chip.host, chip.key);
      })}
      {viewed?.kind === 'image' && (
        <ImageViewer
          src={viewed.src}
          name={viewed.name}
          onApply={(edited) => commands.editAttachment(viewed.id, edited)}
          onClose={() => {
            setViewing(null);
            editorRef.current?.focus({ preventScroll: true });
          }}
        />
      )}
    </>
  );
}

/** The box's events carry the box: its element is the editor the screen reads. */
function asEditor(event: ReactClipboardEvent<HTMLDivElement>): ReactClipboardEvent<ComposerEditorElement> {
  return event as ReactClipboardEvent<ComposerEditorElement>;
}

type ChipHost = { key: string; token: string; host: HTMLElement };

type Latest = RefObject<{
  catalog: readonly SlashCommand[];
  slashCompleted: boolean;
  marks: ComposerMark[];
  onEdit: (editor: ComposerEditorElement, deletedText?: string) => void;
  onCaret: (editor: ComposerEditorElement) => void;
  setChips: (chips: ChipHost[]) => void;
}>;

/**
 * The box's text, caret and chips. The browser edits the text; the box only rebuilds its
 * children when they stop matching the text: a new chip, a line break, pasted markup.
 */
class Box {
  private saved: Span = { start: 0, end: 0 };
  private composing = false;
  private unfolded?: string;
  private pointer = false;
  // One offset at a soft wrap belongs to both the row end and the next row start.
  private rowEnd: number | undefined;
  private hosts = new Map<string, HTMLElement>();
  private chipKeys = '';
  private readonly undo: Array<() => void> = [];

  private readonly root: HTMLElement;
  private readonly latest: Latest;

  constructor(root: HTMLElement, latest: Latest) {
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
    const listen = <K extends keyof HTMLElementEventMap>(type: K, run: (event: HTMLElementEventMap[K]) => void) => {
      root.addEventListener(type, run);
      this.undo.push(() => root.removeEventListener(type, run));
    };
    listen('keydown', (event) => this.chipKey(event));
    listen('beforeinput', (event) => this.beforeInput(event));
    listen('input', (event) => this.edited(event.inputType));
    // A test or an autofill sets `value` and fires change, as it would on a textarea.
    listen('change', () => this.edited());
    listen('compositionstart', () => {
      this.composing = true;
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
      if (event.dataTransfer?.files.length) event.preventDefault();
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
      this.saved = live;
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
    this.build(text);
    this.saved = { start: text.length, end: text.length };
    if (this.focused()) this.place(this.saved);
  }

  paste(text: string) {
    const range = this.selection();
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
    const range = this.selection();
    // Native insertText can leave extra breaks on Enter or when replacing a chip.
    if (
      text !== '\n' && !this.includesChip(range) && this.focused() && typeof document.execCommand === 'function' &&
      document.execCommand('insertText', false, text)
    ) return;
    this.replace(range, text);
  }

  private includesChip({ start, end }: Span) {
    if (start === end) return false;
    const text = this.read();
    for (const { at } of markers(text, this.pattern(text))) {
      if (at >= end) break;
      if (at >= start) return true;
    }
    return false;
  }

  private replace({ start, end }: Span, text: string, deletedText?: string) {
    const value = this.read();
    this.build(value.slice(0, start) + text + value.slice(end));
    this.select(start + text.length, start + text.length);
    this.latest.current.onEdit(this.root as ComposerEditorElement, deletedText);
  }

  /** Copies the selected text, markers as markers. True when it did. */
  copy(clipboard: DataTransfer, cut: boolean): boolean {
    const { start, end } = this.selection();
    if (start === end) return false;
    clipboard.setData('text/plain', this.read().slice(start, end));
    if (cut) this.insert('');
    return true;
  }

  selection(): Span {
    const live = this.live();
    if (live) this.saved = live;
    const length = this.read().length;
    return { start: Math.min(this.saved.start, length), end: Math.min(this.saved.end, length) };
  }

  select(start: number, end: number) {
    const length = this.read().length;
    const from = clamp(start, length);
    this.saved = { start: from, end: Math.max(from, clamp(end, length)) };
    if (this.focused()) this.place(this.saved);
  }

  /** Rebuilds the children when they no longer match the text. Never while composing. */
  normalize() {
    if (this.composing) return;
    const text = this.read();
    if (sameShape(this.shape(), shapeOf(text, this.pattern(text)))) {
      this.syncChips();
      return;
    }
    const live = this.live();
    this.build(text);
    if (live && this.focused()) this.place(live);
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
    let offset = 0;
    for (const [index, node] of this.root.childNodes.entries()) {
      const end = offset + pieceOf(node, index, this.root).length;
      if (node instanceof HTMLElement && node.dataset.mark) {
        const rect = node.getBoundingClientRect();
        edges.push({ at: offset, x: rect.left, rect }, { at: end, x: rect.right, rect });
      }
      offset = end;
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
      if (hit?.offsetNode.parentNode !== this.root || hit.offsetNode.nodeType !== Node.TEXT_NODE) return;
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
    let start = 0;
    for (const [index, node] of this.root.childNodes.entries()) {
      const end = start + pieceOf(node, index, this.root).length;
      if (node instanceof HTMLElement && node.dataset.mark && at === (left ? end : start)) {
        return { start, end, token: node.dataset.mark };
      }
      start = end;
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
    const chip = this.adjacentChip(range.start, backward);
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
    const deleting = type === 'deleteContentBackward' || type === 'deleteContentForward';
    if (this.hosts.size && deleting) {
      this.deleteChip(event, type === 'deleteContentBackward');
    } else if (this.hosts.size && type === 'insertText' && event.data !== null) {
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
    if (type === 'insertParagraph' || type === 'insertLineBreak') {
      event.preventDefault();
      this.insert('\n');
    } else if (type.startsWith('format')) {
      event.preventDefault();
    }
  }

  private edited(inputType?: string) {
    if (this.composing) return;
    // WebKit and Chromium leave a filler <br> when the last character before
    // a chip is deleted. Authored newlines live in text nodes, not this break.
    let deletedAt: number | undefined;
    if (inputType?.startsWith('delete')) {
      for (const host of this.hosts.values()) {
        const before = host.previousSibling;
        const filler = isCaretStop(before) ? before.previousSibling : before;
        if (filler instanceof HTMLBRElement && filler.parentNode === this.root) {
          deletedAt = offsetAt(this.root, this.root, indexOf(filler));
          filler.remove();
        }
      }
    }
    this.normalize();
    if (deletedAt !== undefined) this.select(deletedAt, deletedAt);
    const live = this.live();
    if (live) this.saved = live;
    // Deleting a line break leaves the native caret beside the stop after a chip. Browsers
    // draw it at the line start there.
    if (live && live.start === live.end && inputType?.startsWith('delete') && this.adjacentChip(live.start, true)) {
      this.select(live.start, live.start);
    }
    this.latest.current.onEdit(this.root as ComposerEditorElement);
  }

  private focused(): boolean {
    return this.root.ownerDocument.activeElement === this.root;
  }

  private pattern(text: string): RegExp | null {
    const { marks, catalog, slashCompleted } = this.latest.current;
    const tokens = marks.map((mark) => mark.token).filter(Boolean).map(escape);
    const command = leadingCommand(text, catalog);
    if (command?.name !== this.unfolded) this.unfolded = undefined;
    if (command && !this.unfolded && (slashCompleted || text.trimStart() !== command.name)) {
      tokens.push(`^\\s*(${escape(command.name)})(?=\\s|$)`);
    }
    return tokens.length ? new RegExp(tokens.join('|'), 'g') : null;
  }

  /** The children as a shape, to compare with the shape the text asks for. */
  private shape(): Shape {
    const shape: Shape = [];
    const nodes = this.root.childNodes;
    for (let index = 0; index < nodes.length; index++) {
      const node = nodes[index];
      if (node.nodeType === Node.TEXT_NODE) {
        const data = (node as Text).data;
        if (!data) continue;
        if (shape.length && shape[shape.length - 1].startsWith('t')) shape[shape.length - 1] += data;
        else shape.push(`t${data}`);
      } else if (isCaretStop(node) && node.textContent === (isChip(node.nextSibling) ? '' : caretAnchor)) {
        shape.push('s');
      } else if (node instanceof HTMLElement && node.dataset.mark !== undefined && this.hosts.get(node.dataset.key ?? '') === node) {
        shape.push(`m${node.dataset.mark}`);
      } else if (node instanceof HTMLBRElement && index === nodes.length - 1) {
        shape.push('b');
      } else {
        // Markup the browser or a paste put here: rebuild.
        shape.push('?');
      }
    }
    return shape;
  }

  private build(text: string) {
    this.rowEnd = undefined;
    const document = this.root.ownerDocument;
    const pattern = this.pattern(text);
    const used = new Map<string, HTMLElement>();
    const children: Node[] = [];
    const seen = new Map<string, number>();
    for (const piece of piecesOfText(text, pattern)) {
      if (piece.stop) {
        const stop = document.createElement('span');
        stop.dataset.caretStop = '';
        // Overlay the trailing space on the chip's reserved padding so they wrap together.
        if (piece.text) stop.className = '-ml-(--layout-character)';
        stop.textContent = piece.text;
        children.push(stop);
        continue;
      }
      if (piece.mark === undefined) {
        children.push(document.createTextNode(piece.text));
        continue;
      }
      const count = (seen.get(piece.mark) ?? 0) + 1;
      seen.set(piece.mark, count);
      const key = `${piece.mark}#${count}`;
      const host = this.hosts.get(key) ?? chipHost(document, piece.mark, key);
      used.set(key, host);
      children.push(host);
    }
    // A closing line break shows only above one more line break.
    if (text.endsWith('\n')) children.push(document.createElement('br'));
    this.root.replaceChildren(...children);
    this.hosts = used;
    this.syncChips();
  }

  private syncChips() {
    // Leave one space for the caret without adding whitespace to the message.
    for (const host of this.hosts.values()) {
      host.classList.toggle('pr-(--layout-character)', !/^[ \t.,!?;:…]/.test(host.nextSibling?.textContent ?? ''));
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
  if (node instanceof HTMLBRElement) {
    // The last break of the box or of a line block only holds the line open.
    return node === node.parentNode?.lastChild && (node.parentNode === root || isBlock(node.parentNode)) ? '' : '\n';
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
  let at = 0;
  const nodes = root.childNodes;
  for (let index = 0; index < nodes.length; index++) {
    const node = nodes[index];
    const length = pieceOf(node, index, root).length;
    if (node.nodeType === Node.TEXT_NODE) {
      if (offset === at + length && isCaretStop(node.nextSibling)) return [node.nextSibling, 0];
      if (offset <= at + length) return [node, offset - at];
    } else if (offset <= at) {
      if (isCaretStop(node) && node.firstChild instanceof Text && node.firstChild.data.startsWith(caretAnchor)) {
        return [node.firstChild, 1];
      }
      return isCaretStop(node) ? [node, 0] : [root, index];
    } else if (offset < at + length) {
      return [root, offset - at < length / 2 ? index : index + 1];
    }
    at += length;
  }
  const last = root.lastChild;
  return [root, last instanceof HTMLBRElement ? nodes.length - 1 : nodes.length];
}

function indexOf(node: Node): number {
  return Array.prototype.indexOf.call(node.parentNode?.childNodes ?? [], node);
}

/** The shape the text asks for. */
function shapeOf(text: string, pattern: RegExp | null): Shape {
  const shape: Shape = [];
  for (const piece of piecesOfText(text, pattern)) {
    if (piece.stop) {
      shape.push('s');
      continue;
    }
    if (piece.mark !== undefined) shape.push(`m${piece.mark}`);
    else if (piece.text) shape.push(`t${piece.text}`);
  }
  if (text.endsWith('\n')) shape.push('b');
  return shape;
}

function sameShape(left: Shape, right: Shape): boolean {
  return left.length === right.length && left.every((part, index) => part === right[index]);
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

function isChip(node: Node | null): boolean {
  return node instanceof HTMLElement && node.dataset.mark !== undefined;
}

type Piece = { text: string; mark?: string; stop?: boolean };

function needsSpace(text: string) {
  return !/^[\s.,!?;:…)}\]]/.test(text);
}

/** Keep the common keystroke path free of URL parsing. */
function* markers(text: string, pattern: RegExp | null) {
  const parts = text.includes(':') || text.includes(SESSION_ID_MARKER_PREFIX) ? messageLinkParts(text) : [text];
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

function piecesOfText(text: string, pattern: RegExp | null): Piece[] {
  const pieces: Piece[] = [];
  let offset = 0;
  for (const { at, token } of markers(text, pattern)) {
    if (at > offset) pieces.push({ text: text.slice(offset, at) });
    // Browsers can skip a chip at a line start or beside another chip without an editable stop.
    if (at === offset || text[at - 1] === '\n') pieces.push({ text: '', stop: true });
    pieces.push({ text: token, mark: token });
    offset = at + token.length;
    // Browsers draw the caret at the line start or not at all between a chip and a line break.
    if (text[offset] === '\n') pieces.push({ text: caretAnchor, stop: true });
  }
  if (offset < text.length) pieces.push({ text: text.slice(offset) });
  // WebKit can type before a trailing chip when the selection ends on the editor itself.
  else if (offset > 0) pieces.push({ text: caretAnchor, stop: true });
  return pieces;
}

function clamp(value: number, length: number): number {
  return Math.max(0, Math.min(Number.isFinite(value) ? value : length, length));
}

function escape(text: string): string {
  return text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
}
