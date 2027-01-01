// @vitest-environment jsdom
import { act, fireEvent, render } from '@testing-library/react';
import { useRef } from 'react';
import { describe, expect, it, vi } from 'vitest';

import { LinkedText, WebLink } from '@/components/LinkedText';
import { OpenPathContext } from '@/lib/open-path';
import { OpenSessionContext, SessionLinksContext } from '@/lib/open-session';
import { ComposerEditor } from './ComposerEditor';
import type { ComposerEditorElement } from './composer-box';
import type { ComposerMark } from '@/components/MarkChip';
import { sessionRow } from '@/test-wire';

const commands = { openPaste: () => {}, removePaste: () => {}, editAttachment: () => {}, removeAttachment: () => {} };
const image: ComposerMark = { token: '[IMAGE:aaaaaaaaaaaa]', name: 'image.png', kind: 'image', id: 'a', src: 'blob:image' };

const chips: ComposerMark[] = [image, { kind: 'paste', token: '[Pasted:aaaaaaaaaaaa]', id: 'aaaaaaaaaaaa', name: 'paste' }];

function Composer({ marks = [image], onEdit = () => {} }: { marks?: ComposerMark[]; onEdit?: (editor: ComposerEditorElement) => void }) {
  const editor = useRef<ComposerEditorElement>(null);
  return (
    <ComposerEditor
      editorRef={editor}
      marks={marks}
      commands={commands}
      disabled={false}
      placeholder="Message Vis"
      className=""
      onEdit={onEdit}
      onCaret={() => {}}
      onKeyDown={() => {}}
      onPaste={() => {}}
      onCopy={() => {}}
      onFocus={() => {}}
      aria-label="Message Vis"
      aria-autocomplete="list"
      aria-haspopup="listbox"
    />
  );
}

function mount(text: string, props: Parameters<typeof Composer>[0] = {}) {
  const view = render(<Composer {...props} />);
  const editor = view.getByRole('textbox', { name: 'Message Vis' }) as ComposerEditorElement;
  act(() => {
    editor.value = text;
  });
  return { ...view, editor };
}

describe('ComposerEditor', () => {
  it.each(chips)('keeps the remove segment separate from opening the $kind chip', (mark) => {
    const remove = vi.spyOn(commands, mark.kind === 'image' ? 'removeAttachment' : 'removePaste');
    const open = vi.spyOn(commands, 'openPaste');
    try {
      const { getByRole, editor } = mount(mark.token, { marks: chips });
      const action = getByRole('button', { name: 'Remove ' + mark.name });
      const chip = editor.querySelector('[data-slot="chip"]');
      expect(chip).toContainElement(action);
      expect(chip?.querySelectorAll('button')).toHaveLength(2);
      expect(action.parentElement).toHaveAttribute('data-slot', 'chip-remove');
      expect(fireEvent.mouseDown(action)).toBe(false);
      fireEvent.click(action);
      expect(remove).toHaveBeenCalledOnce();
      expect(open).not.toHaveBeenCalled();
      expect(editor.ownerDocument.querySelector('dialog[open]')).toBeNull();
    } finally {
      remove.mockRestore();
      open.mockRestore();
    }
  });

  // Regression: a chip button prevents mousedown to keep the keyboard, so a drag from it
  // selected nothing. The drag selects by hand, and its closing click opens nothing.
  it('treats a mouse drag from a chip as a selection, not a press', () => {
    const openPaste = vi.spyOn(commands, 'openPaste');
    try {
      const { getByRole } = mount('See [Pasted:aaaaaaaaaaaa] here', { marks: chips });
      const chip = getByRole('button', { name: 'Edit paste' });
      fireEvent.mouseDown(chip, { button: 0, clientX: 10, clientY: 5 });
      fireEvent.mouseMove(window, { clientX: 60, clientY: 5 });
      fireEvent.mouseUp(window);
      fireEvent.click(chip);
      expect(openPaste).not.toHaveBeenCalled();
      fireEvent.mouseDown(chip, { button: 0, clientX: 10, clientY: 5 });
      fireEvent.mouseUp(window);
      fireEvent.click(chip);
      expect(openPaste).toHaveBeenCalledWith('aaaaaaaaaaaa');
    } finally {
      openPaste.mockRestore();
    }
  });

  it('keeps command text on copy and unfolds it on Backspace', () => {
    const { editor } = mount('/goal do /goal');
    expect(editor.querySelectorAll('[data-command]')).toHaveLength(1);
    expect(editor.querySelector('[data-command]')?.textContent).toBe('GOAL');
    editor.focus();
    editor.setSelectionRange(0, 5);
    const setData = vi.fn();
    fireEvent.copy(editor, { clipboardData: { setData } });
    expect(setData).toHaveBeenCalledWith('text/plain', '/goal');
    editor.setSelectionRange(5, 5);
    fireEvent.keyDown(editor, { key: 'Backspace' });
    expect(editor.querySelector('[data-command]')).toBeNull();
    expect(editor.value).toBe('/goal do /goal');
    expect(editor.selectionStart).toBe(5);
  });

  it('reveals a wrapped image at the caret once, then leaves touch scrolling alone', () => {
    const { editor, rerender } = mount('line\n'.repeat(12), { marks: [] });
    editor.focus();
    let top = 112;
    Object.defineProperties(editor, {
      scrollHeight: { get: () => editor.querySelector('[data-mark] button') ? 208 : 192 },
      clientHeight: { value: 80 },
      scrollTop: {
        get: () => top,
        set: (value: number) => { top = Math.min(value, editor.scrollHeight - editor.clientHeight); },
      },
    });
    act(() => { editor.value += image.token; });
    rerender(<Composer marks={[image]} />);
    expect(editor.scrollTop).toBe(128);
    editor.scrollTop = 32;
    fireEvent.scroll(editor);
    fireEvent(document, new Event('selectionchange'));
    rerender(<Composer marks={[{ ...image }]} />);
    expect(editor.scrollTop).toBe(32);
  });

  it('places the caret after the pasted image once its buttons have width', () => {
    const { editor, rerender } = mount('text ', { marks: [] });
    editor.focus();
    act(() => { editor.value += image.token; });
    const selection = document.getSelection()!;
    const collapse = vi.spyOn(selection, 'collapse');
    try {
      rerender(<Composer marks={[image]} />);
      const stop = editor.querySelector('[data-mark]')!.nextSibling!;
      expect(collapse).toHaveBeenCalledWith(stop.firstChild, 1);
      expect(editor.selectionStart).toBe(editor.textLength);
    } finally {
      collapse.mockRestore();
    }
  });

  it.each(chips)('anchors the iOS caret in a space after the $kind chip without sending it', (mark) => {
    const text = `first\nsecond\n${mark.token}`;
    const { editor } = mount(text, { marks: [mark] });
    editor.focus();
    const selection = document.getSelection()!;
    expect(selection.anchorNode?.textContent).toBe('\u00a0');
    expect(selection.anchorOffset).toBe(1);
    expect(editor.value).toBe(text);
    expect(editor.selectionStart).toBe(text.length);
  });

  // User report: Backspace on the empty line under a chip drew the caret at the line start.
  it.each(chips)('anchors the caret after a $kind chip that ends an earlier line', (mark) => {
    const { editor } = mount(`see ${mark.token}\n\nnext`, { marks: [mark] });
    const end = 4 + mark.token.length;
    editor.focus();
    editor.setSelectionRange(end + 1, end + 1);
    const text = editor.lastChild as Text;
    text.deleteData(0, 1);
    // The browser leaves the caret before the remaining line break.
    document.getSelection()!.collapse(text, 0);
    fireEvent.input(editor, { inputType: 'deleteContentBackward' });
    const stop = editor.querySelector('[data-mark]')!.nextSibling!;
    expect(stop.textContent).toBe('\u00a0');
    expect(document.getSelection()!.anchorNode).toBe(stop.firstChild);
    expect(document.getSelection()!.anchorOffset).toBe(1);
    expect(editor.value).toBe(`see ${mark.token}\nnext`);
    expect(editor.selectionStart).toBe(end);
  });

  it.each(chips)('restores the typing position after pressing the $kind chip', (mark) => {
    const { editor, getByRole } = mount(`${mark.token} more text`, { marks: [mark] });
    const at = mark.token.length + 5;
    editor.focus();
    editor.setSelectionRange(at, at);
    const button = getByRole('button', { name: /^(Open|Edit) / });
    fireEvent.pointerDown(button);
    fireEvent.mouseDown(button);
    // The dialog takes focus and the browser drops the editable selection.
    editor.blur();
    document.getSelection()?.removeAllRanges();
    editor.focus();
    expect(document.getSelection()?.anchorNode).toBe(editor.lastChild);
    expect(editor.selectionStart).toBe(at);
  });

  it('dismisses the keyboard when opening an image chip', () => {
    const { editor, getByRole } = mount(image.token);
    act(() => editor.focus());
    expect(document.activeElement).toBe(editor);
    fireEvent.click(getByRole('button', { name: 'Open image.png full screen' }));
    expect(getByRole('dialog')).toBeTruthy();
    expect(document.activeElement).not.toBe(editor);
  });

  // User report: the message box jumped when the picture closed, because focus raised the keyboard again.
  it.each([['touch', false], ['mouse', true]])('after a picture closes, %s focus on the box is %s', (_, isFine) => {
    const media = vi.spyOn(window, 'matchMedia').mockImplementation((query) => ({
      matches: isFine && query.includes('pointer: fine'), media: query, addEventListener() {}, removeEventListener() {},
    }) as unknown as MediaQueryList);
    try {
      const { editor, getByRole, queryByRole } = mount(image.token);
      act(() => editor.focus());
      fireEvent.click(getByRole('button', { name: 'Open image.png full screen' }));
      fireEvent.click(getByRole('button', { name: 'Close image.png' }));
      expect(queryByRole('dialog')).toBeNull();
      expect(document.activeElement === editor).toBe(isFine);
    } finally {
      media.mockRestore();
    }
  });

  // User report: the chip was drawn over the marker's unseen characters, so a long
  // marker left a gap and a wide chip covered the words beside it.
  it('puts the chip in the text in place of its marker', () => {
    const { editor, getByRole } = mount('see [IMAGE:aaaaaaaaaaaa] here');
    const [before, chip, after] = [...editor.childNodes];
    expect(editor.childNodes).toHaveLength(3);
    expect(before.textContent).toBe('see ');
    expect((chip as HTMLElement).dataset.mark).toBe('[IMAGE:aaaaaaaaaaaa]');
    expect(chip.contains(getByRole('button', { name: 'Open image.png full screen' }))).toBe(true);
    expect(after.textContent).toBe(' here');
    expect(editor.textContent).not.toContain('[IMAGE');
    expect(editor.value).toBe('see [IMAGE:aaaaaaaaaaaa] here');
  });

  it.each(chips)(
    'gives the caret an editable stop before a line-leading $kind chip', (mark) => {
      const prefix = 'first\n';
      const { editor } = mount(prefix + mark.token, { marks: [mark] });
      editor.focus();
      fireEvent.keyDown(editor, { key: 'ArrowLeft' });
      expect(editor.selectionStart).toBe(prefix.length);
      const stop = editor.querySelector('[data-mark]')!.previousSibling!;
      expect(stop.textContent).toBe('');
      expect(document.getSelection()?.anchorNode).toBe(stop);
      fireEvent.keyDown(editor, { key: 'ArrowRight' });
      expect(editor.selectionStart).toBe(editor.textLength);
      expect(editor.value).toBe(prefix + mark.token);
    },
  );

  it.each(chips)('keeps a space typed at the start before a $kind chip', (mark) => {
    const { editor } = mount(mark.token, { marks: [mark] });
    editor.focus();
    editor.setSelectionRange(0, 0);
    const stop = document.getSelection()!.anchorNode!;
    expect(stop).toBe(editor.querySelector('[data-mark]')!.previousSibling);
    stop.appendChild(document.createTextNode(' '));
    document.getSelection()!.collapse(stop, 1);
    fireEvent.input(editor);
    expect(editor.value).toBe(` ${mark.token}`);
    expect(editor.selectionStart).toBe(1);
  });

  it.each(chips)('keeps a period typed after a lone $kind chip on its right', (mark) => {
    const { editor } = mount(mark.token, { marks: [mark] });
    editor.focus();
    const chip = editor.querySelector('[data-mark]')!;
    const stop = document.getSelection()!.anchorNode!;
    expect(stop.parentNode).toBe(chip.nextSibling);
    const offset = document.getSelection()!.anchorOffset;
    (stop as Text).insertData(offset, '.');
    document.getSelection()!.collapse(stop, offset + 1);
    fireEvent.input(editor);
    expect(editor.value).toBe(`${mark.token}.`);
    expect(editor.selectionStart).toBe(mark.token.length + 1);
    expect(chip.classList.contains('pr-(--layout-character)')).toBe(false);
  });

  // User report: `([IMAGE:aaaaaaaaaaaa])` looked like `([IMAGE:aaaaaaaaaaaa] )`.
  it.each([')', ']', '}'])('leaves no gap between a chip and a closing %s', (closing) => {
    const { editor } = mount(`(${image.token}${closing} end`);
    expect(editor.querySelector('[data-mark]')).not.toHaveClass('pr-(--layout-character)');
    expect(editor.value).toBe(`(${image.token}${closing} end`);
  });

  it('steps across a lone chip in either direction without changing the text', () => {
    const { editor } = mount(image.token);
    editor.focus();
    expect(fireEvent.keyDown(editor, { key: 'ArrowLeft' })).toBe(false);
    expect(editor.selectionStart).toBe(0);
    expect(fireEvent.keyDown(editor, { key: 'ArrowRight' })).toBe(false);
    expect(editor.selectionStart).toBe(image.token.length);
    expect(editor.value).toBe(image.token);
  });

  it.each(['', 'line\n'])('ignores a browser filler break after deleting text before a chip (%s)', (prefix) => {
    const { editor } = mount(`${prefix}x[Pasted:aaaaaaaaaaaa]`, { marks: chips });
    editor.focus();
    const chip = editor.querySelector('[data-mark="[Pasted:aaaaaaaaaaaa]"]')!;
    const text = chip.previousSibling as Text;
    text.deleteData(text.length - 1, 1);
    const filler = document.createElement('br');
    editor.insertBefore(filler, chip);
    document.getSelection()!.collapse(editor, Array.from(editor.childNodes).indexOf(filler));
    fireEvent.input(editor, { inputType: 'deleteContentBackward' });
    expect(editor.value).toBe(`${prefix}[Pasted:aaaaaaaaaaaa]`);
    expect(editor.selectionStart).toBe(prefix.length);
  });

  it('restores the caret before the chip when deletion leaves a filler after a newline', () => {
    const { editor } = mount('line\nx[IMAGE:aaaaaaaaaaaa]');
    editor.focus();
    const text = editor.firstChild as Text;
    text.deleteData(text.length - 1, 1);
    const filler = document.createElement('br');
    editor.insertBefore(filler, text.nextSibling);
    // Chromium can move the native selection past the chip.
    document.getSelection()!.collapse(editor, 3);
    fireEvent.input(editor, { inputType: 'deleteContentBackward' });
    expect(editor.value).toBe('line\n[IMAGE:aaaaaaaaaaaa]');
    expect(editor.selectionStart).toBe(5);
  });

  it('pastes over a selected chip without a native filler line break', () => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa][Pasted:aaaaaaaaaaaa]', { marks: chips });
    editor.focus();
    editor.setSelectionRange(0, image.token.length);
    Object.defineProperty(document, 'execCommand', { configurable: true, value: () => true });
    try {
      fireEvent.paste(editor, { clipboardData: { files: [], getData: () => 'abc' } });
      expect(editor.value).toBe('abc[Pasted:aaaaaaaaaaaa]');
      expect(editor.selectionStart).toBe(3);
    } finally {
      Reflect.deleteProperty(document, 'execCommand');
    }
  });

  it('keeps an editable gap between adjacent chips through typing and movement', () => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa][Pasted:aaaaaaaaaaaa]', { marks: chips });
    editor.focus();
    fireEvent.keyDown(editor, { key: 'ArrowLeft' });
    const stop = document.getSelection()!.anchorNode!;
    expect(stop).toBe(editor.querySelector('[data-mark]')!.nextSibling);
    stop.appendChild(document.createTextNode('  ą'));
    document.getSelection()!.collapse(stop, 1);
    fireEvent.input(editor);
    expect(editor.value).toBe('[IMAGE:aaaaaaaaaaaa]  ą[Pasted:aaaaaaaaaaaa]');
    expect(editor.selectionStart).toBe(image.token.length + 3);
    fireEvent.keyDown(editor, { key: 'ArrowRight' });
    expect(editor.selectionStart).toBe(editor.textLength);
  });

  it.each(['deleteContentBackward', 'deleteContentForward'])('deletes only the adjacent chip on %s', (inputType) => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa][Pasted:aaaaaaaaaaaa]', { marks: chips });
    editor.focus();
    editor.setSelectionRange(image.token.length, image.token.length);
    fireEvent(editor, new InputEvent('beforeinput', { cancelable: true, inputType }));
    const backward = inputType === 'deleteContentBackward';
    expect(editor.value).toBe(backward ? '[Pasted:aaaaaaaaaaaa]' : image.token);
    expect(editor.selectionStart).toBe(backward ? 0 : image.token.length);
  });

  it('extends and retracts a selection across adjacent chips and replaces just the selection', () => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa][Pasted:aaaaaaaaaaaa]', { marks: chips });
    editor.focus();
    for (const key of ['ArrowLeft', 'ArrowLeft', 'ArrowRight']) fireEvent.keyDown(editor, { key, shiftKey: true });
    expect(editor.selectionStart).toBe(image.token.length);
    expect(editor.selectionEnd).toBe(editor.textLength);
    fireEvent(editor, new InputEvent('beforeinput', { cancelable: true, inputType: 'insertText', data: 'x' }));
    expect(editor.value).toBe('[IMAGE:aaaaaaaaaaaa]x');
    expect(editor.selectionStart).toBe(editor.textLength);
  });

  it.each([0, image.token.length])('moves vertically on the same side of each chip at column %i', (column) => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa]\n[Pasted:aaaaaaaaaaaa]\n[IMAGE:aaaaaaaaaaaa]', { marks: chips });
    const hosts = editor.querySelectorAll<HTMLElement>('[data-mark]');
    hosts.forEach((host, i) => vi.spyOn(host, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, i * 16, 90, 16)));
    editor.focus();
    editor.setSelectionRange(column, column);
    fireEvent.keyDown(editor, { key: 'ArrowDown' });
    const middle = image.token.length + 1 + (column ? chips[1].token.length : 0);
    expect(editor.selectionStart).toBe(middle);
    fireEvent.keyDown(editor, { key: 'ArrowDown', shiftKey: true });
    expect([editor.selectionStart, editor.selectionEnd]).toEqual([middle, editor.value.lastIndexOf(image.token) + column]);
    fireEvent.keyDown(editor, { key: 'ArrowUp', shiftKey: true });
    expect([editor.selectionStart, editor.selectionEnd]).toEqual([middle, middle]);
    fireEvent.keyDown(editor, { key: 'ArrowUp' });
    expect(editor.selectionStart).toBe(column);
  });

  it('moves between wrapped rows without skipping a column', () => {
    const { editor } = mount(image.token.repeat(6));
    editor.querySelectorAll<HTMLElement>('[data-mark]').forEach((host, i) => {
      vi.spyOn(host, 'getBoundingClientRect').mockReturnValue(new DOMRect(i % 2 * 90, Math.floor(i / 2) * 16, 90, 16));
    });
    editor.focus();
    editor.setSelectionRange(3 * image.token.length, 3 * image.token.length);
    fireEvent.keyDown(editor, { key: 'ArrowUp' });
    expect(editor.selectionStart).toBe(image.token.length);
    fireEvent.keyDown(editor, { key: 'ArrowDown', shiftKey: true });
    expect([editor.selectionStart, editor.selectionEnd]).toEqual([image.token.length, 3 * image.token.length]);
    editor.setSelectionRange(6 * image.token.length, 6 * image.token.length);
    fireEvent.keyDown(editor, { key: 'ArrowUp' });
    expect(editor.selectionStart).toBe(4 * image.token.length);
    fireEvent.keyDown(editor, { key: 'ArrowDown' });
    expect(editor.selectionStart).toBe(6 * image.token.length);
  });

  it('selects only the line break between chips in either direction', () => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa]\n[Pasted:aaaaaaaaaaaa]', { marks: chips });
    editor.focus();
    const end = image.token.length;
    for (const [at, key] of [[end, 'ArrowRight'], [end + 1, 'ArrowLeft']] as const) {
      editor.setSelectionRange(at, at);
      fireEvent.keyDown(editor, { key, shiftKey: true });
      expect([editor.selectionStart, editor.selectionEnd]).toEqual([end, end + 1]);
    }
  });

  it('leaves vertical movement to the browser when the next column contains text', () => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa]\nplain text [IMAGE:aaaaaaaaaaaa]');
    editor.querySelectorAll<HTMLElement>('[data-mark]').forEach((host, i) => {
      vi.spyOn(host, 'getBoundingClientRect').mockReturnValue(new DOMRect(i * 120, i * 16, 90, 16));
    });
    editor.focus();
    editor.setSelectionRange(0, 0);
    expect(fireEvent.keyDown(editor, { key: 'ArrowDown' })).toBe(true);
  });

  it('shows which of several chips is selected, then clears the highlight', () => {
    const { editor } = mount(image.token.repeat(3));
    editor.focus();
    editor.setSelectionRange(image.token.length, 2 * image.token.length);
    fireEvent(document, new Event('selectionchange'));
    const hosts = editor.querySelectorAll('[data-mark]');
    expect(Array.from(editor.querySelectorAll('[data-selected]'))).toEqual([hosts[1]]);
    editor.setSelectionRange(2 * image.token.length, 2 * image.token.length);
    fireEvent(document, new Event('selectionchange'));
    expect(editor.querySelector('[data-selected]')).toBeNull();
  });

  it('uses the text under the chip edge instead of jumping to a later chip on that row', () => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa]\nplain text [IMAGE:aaaaaaaaaaaa]');
    const [first, second] = editor.querySelectorAll<HTMLElement>('[data-mark]');
    vi.spyOn(first, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 90, 16));
    vi.spyOn(second, 'getBoundingClientRect').mockReturnValue(new DOMRect(120, 16, 90, 16));
    editor.focus();
    editor.setSelectionRange(0, 0);
    Object.defineProperty(document, 'caretPositionFromPoint', {
      configurable: true, value: () => ({ offsetNode: first.nextSibling!.nextSibling, offset: 1 }),
    });
    try {
      fireEvent.keyDown(editor, { key: 'ArrowDown' });
      expect(editor.selectionStart).toBe(image.token.length + 1);
    } finally {
      Reflect.deleteProperty(document, 'caretPositionFromPoint');
    }
  });

  it('leaves text, selections and modified arrows to the browser', () => {
    const { editor } = mount('a[IMAGE:aaaaaaaaaaaa]b');
    editor.focus();
    editor.setSelectionRange(1, 1);
    expect(fireEvent.keyDown(editor, { key: 'ArrowLeft' })).toBe(true);
    expect(fireEvent.keyDown(editor, { key: 'ArrowRight', altKey: true })).toBe(true);
    editor.setSelectionRange(1, 2 + image.token.length);
    expect(fireEvent.keyDown(editor, { key: 'ArrowRight' })).toBe(true);
  });

  it('keeps the caret off the middle of a marker', () => {
    const { editor } = mount('see [IMAGE:aaaaaaaaaaaa] here');
    editor.focus();
    const end = editor.value.indexOf(' here');
    editor.setSelectionRange(end, end);
    expect(editor.selectionStart).toBe(end);
    const selection = document.getSelection()!;
    expect(selection.anchorNode?.textContent).toBe(' here');
    editor.setSelectionRange(6, 6);
    document.getSelection()!.setBaseAndExtent(editor, 1, editor, 1);
    expect(editor.selectionStart).toBe(4);
  });

  it('turns a marker into its chip once the chip is known', () => {
    const { editor, rerender } = mount('a [IMAGE:aaaaaaaaaaaa]', { marks: [] });
    expect(editor.querySelector('[data-mark]')).toBeNull();
    act(() => rerender(<Composer marks={[image]} />));
    expect(editor.querySelector('[data-mark]')).not.toBeNull();
    expect(editor.value).toBe('a [IMAGE:aaaaaaaaaaaa]');
  });

  it.each(['insertParagraph', 'insertLineBreak'])('keeps two %s breaks after an image at the caret', (inputType) => {
    const { editor } = mount('[IMAGE:aaaaaaaaaaaa] text');
    editor.focus();
    const at = image.token.length + 3;
    editor.setSelectionRange(at, at);
    // Native insertText can split the editable into blocks and reset the selection.
    const native = vi.fn(() => true);
    Object.defineProperty(document, 'execCommand', { configurable: true, value: native });
    try {
      for (let i = 0; i < 2; i++) {
        fireEvent(editor, new InputEvent('beforeinput', { bubbles: true, cancelable: true, inputType }));
      }
      expect(editor.value).toBe('[IMAGE:aaaaaaaaaaaa] te\n\nxt');
      expect(editor.selectionStart).toBe(at + 2);
      expect(editor.selectionEnd).toBe(at + 2);
    } finally {
      Reflect.deleteProperty(document, 'execCommand');
    }
  });

  it('types a line break as a newline and keeps the last line open', () => {
    const onEdit = vi.fn();
    const { editor } = mount('one', { onEdit });
    editor.focus();
    editor.setSelectionRange(3, 3);
    fireEvent(editor, new InputEvent('beforeinput', { bubbles: true, cancelable: true, inputType: 'insertParagraph' }));
    expect(editor.value).toBe('one\n');
    expect(editor.lastChild?.nodeName).toBe('BR');
    expect(editor.selectionStart).toBe(4);
    expect(onEdit).toHaveBeenCalledTimes(1);
  });

  it('keeps pasted markup out: the box holds plain text and chips', () => {
    const { editor } = mount('a [IMAGE:aaaaaaaaaaaa]');
    const bold = document.createElement('b');
    bold.textContent = ' bold';
    editor.append(bold);
    fireEvent.input(editor);
    expect(editor.querySelector('b')).toBeNull();
    expect(editor.value).toBe('a [IMAGE:aaaaaaaaaaaa] bold');
    expect(editor.querySelector('[data-mark]')).not.toBeNull();
  });

  it('pastes a titled session link and keeps the marker for copy and editing', () => {
    const sid = '12f8ed34-e06b-4604-8a57-dc6cc791ffc1';
    const marker = `vis_session_id#${sid}`;
    const open = vi.fn();
    const client = {
      cachedSession: () => sessionRow({ id: sid, title: 'Session links' }),
      cachedSessions: () => null,
      session: vi.fn(),
    };
    const view = render(
      <SessionLinksContext.Provider value={client}>
        <OpenSessionContext.Provider value={open}><Composer /></OpenSessionContext.Provider>
      </SessionLinksContext.Provider>,
    );
    const editor = view.getByRole('textbox') as ComposerEditorElement;
    editor.focus();
    fireEvent.paste(editor, { clipboardData: { files: [], getData: () => `See ${marker}` } });
    const link = view.getByRole('link', { name: 'Session links' });
    expect(link.querySelector('img')?.getAttribute('src')).toBe('/assets/vis-icon.svg');
    expect(editor.value).toBe(`See ${marker}`);
    expect(editor.selectionStart).toBe(editor.value.length);
    fireEvent.click(link);
    expect(open).toHaveBeenCalledWith(sid);
    editor.setSelectionRange(4, editor.value.length);
    const setData = vi.fn();
    fireEvent.copy(editor, { clipboardData: { setData } });
    expect(setData).toHaveBeenCalledWith('text/plain', marker);
    editor.setSelectionRange(editor.value.length, editor.value.length);
    fireEvent.keyDown(editor, { key: 'Backspace' });
    expect(editor.value).toBe('See ');
  });

  it.each(['', 'next', ' next'])('puts the caret after one space when pasting a session before %j', (suffix) => {
    const marker = 'vis_session_id#12f8ed34-e06b-4604-8a57-dc6cc791ffc1';
    const { editor } = mount(suffix);
    editor.focus();
    editor.setSelectionRange(0, 0);
    fireEvent.paste(editor, { clipboardData: { files: [], getData: () => marker } });
    expect(editor.value).toBe(`${marker} ${suffix.trimStart()}`);
    expect(editor.selectionStart).toBe(marker.length + 1);
    expect(editor.querySelector('a')).not.toBeNull();
  });

  it('keeps sessions in code literal and sessions inside URLs part of the URL', () => {
    const marker = 'vis_session_id#12f8ed34-e06b-4604-8a57-dc6cc791ffc1';
    const text = `\`${marker}\` https://example.org/${marker} [IMAGE:aaaaaaaaaaaa]${marker}`;
    const { editor } = mount(text);
    expect(editor.querySelectorAll('[data-mark]')).toHaveLength(3);
    expect(editor.querySelectorAll('a')[0].getAttribute('href')).toBe(`https://example.org/${marker}`);
    expect(editor.querySelectorAll('a')[1].textContent).toBe(marker);
    expect(editor.value).toBe(text);
  });

  it.each(['http://example.org', 'mailto:user@example.org'])('pastes %s as a link with room to type', (url) => {
    const { editor } = mount('');
    editor.focus();
    fireEvent.paste(editor, { clipboardData: { files: [], getData: () => url } });
    expect(editor.querySelector('a')?.getAttribute('href')).toBe(url);
    expect(editor.value).toBe(`${url} `);
    expect(editor.selectionStart).toBe(editor.value.length);
  });

  it('opens a pasted file on the gateway', () => {
    const open = vi.fn();
    const view = render(<OpenPathContext.Provider value={open}><Composer /></OpenPathContext.Provider>);
    const editor = view.getByRole('textbox') as ComposerEditorElement;
    const url = 'file:///tmp/one%20two.txt';
    fireEvent.paste(editor, { clipboardData: { files: [], getData: () => url } });
    fireEvent.click(view.getByRole('button', { name: url }));
    expect(open).toHaveBeenCalledWith('/tmp/one two.txt');
    expect(editor.value).toBe(`${url} `);
  });

  it.each(chips)('turns the gap after a $kind chip into a real space when typing', (mark) => {
    const { editor } = mount(mark.token, { marks: [mark] });
    editor.focus();
    fireEvent(editor, new InputEvent('beforeinput', { cancelable: true, inputType: 'insertText', data: 'a' }));
    expect(editor.value).toBe(`${mark.token} a`);
  });

  it('separates a pasted address from the word before it', () => {
    const { editor } = mount('See');
    editor.focus();
    fireEvent.paste(editor, { clipboardData: { files: [], getData: () => 'https://example.org' } });
    expect(editor.value).toBe('See https://example.org ');
    expect(editor.querySelector('a')).not.toBeNull();
  });

  it('uses the copied title in the editor and transcript without changing the address', () => {
    const url = 'https://docs.example.org/guide';
    const { editor } = mount('');
    editor.focus();
    fireEvent.paste(editor, { clipboardData: { files: [], getData: (type: string) =>
      type === 'text/html' ? `<a href="${url}">A &amp; B</a>` : url } });
    expect(editor.querySelector('a')?.textContent).toBe('A & B');
    expect(editor.value).toBe(`${url} `);
    const view = render(<p><LinkedText text={url} openPath={null} /><WebLink href={url} label="My label" /></p>);
    expect(view.container.textContent).toBe('A & BMy label');
    expect(view.container.querySelector('a')?.getAttribute('href')).toBe(url);
  });

  it('reads the page title once for a pasted address without clipboard metadata', async () => {
    const url = 'https://docs.example.org/manual';
    const fetch = vi.fn().mockResolvedValue(new Response('<title>Manual &amp; tips</title>', {
      headers: { 'Content-Type': 'text/html; charset=utf-8' },
    }));
    vi.stubGlobal('fetch', fetch);
    try {
      const { editor, findAllByRole } = mount('');
      editor.focus();
      for (let n = 0; n < 2; n++) fireEvent.paste(editor, { clipboardData: {
        files: [], types: ['text/plain'], getData: (type: string) => type === 'text/plain' ? url : '',
      } });
      expect(await findAllByRole('link', { name: 'Manual & tips' })).toHaveLength(2);
      expect(fetch).toHaveBeenCalledExactlyOnceWith(url, expect.objectContaining({ credentials: 'omit', redirect: 'error' }));
      expect(editor.value).toBe(`${url} ${url} `);
    } finally {
      vi.unstubAllGlobals();
    }
  });

  it('pastes plain text at the caret', () => {
    const { editor } = mount('ab');
    editor.focus();
    editor.setSelectionRange(1, 1);
    fireEvent.paste(editor, { clipboardData: { files: [], getData: () => '<x>\r\n' } });
    expect(editor.value).toBe('a<x>\nb');
    expect(editor.selectionStart).toBe(5);
  });

  // User report: the box showed `#` and `**` in front of words that already looked like Markdown.
  it('shows Markdown without its marks and keeps them in its value', () => {
    const text = '# Plan\nRaz **dwa** i `trzy`\n- a\n1. b\n- [x] c\n> d\n```ts\nconst e = 1;\n```';
    const { editor } = mount(text);
    expect(editor.value).toBe(text);
    expect(editor.textContent).toBe('Plan\nRaz dwa i trzy\nabcdconst e = 1;');
    const blocks = [...editor.querySelectorAll<HTMLElement>('[data-block]')];
    expect(blocks.map((block) => block.dataset.marker ?? block.dataset.task ?? '')).toEqual(['•', '1.', 'done', '', '']);
    const look = (words: string) => [...editor.querySelectorAll<HTMLElement>('[data-run]')].find((run) => run.textContent === words)?.className;
    expect(look('Plan')).toContain('type-');
    expect(look('dwa')).toBeTruthy();
    expect(look('trzy')).toContain('bg-');
  });

  it('keeps the caret and the words on their side of a hidden mark', () => {
    const { editor } = mount('**ab** c');
    editor.focus();
    const type = (at: number, data: string) => {
      editor.setSelectionRange(at, at);
      fireEvent(editor, new InputEvent('beforeinput', { inputType: 'insertText', data, bubbles: true, cancelable: true }));
      return `${editor.value} @${editor.selectionStart}`;
    };
    expect(type(4, 'x')).toBe('**abx** c @5');
    expect(type(7, 'y')).toBe('**abx**y c @8');
  });

  it.each([
    ['Backspace', '# |Plan', '|Plan'],
    ['Backspace', '- a\n- |b', '- a\n|b'],
    ['Backspace', 'a **b**|', 'a |'],
    ['Delete', 'a|\n- b', 'a|b'],
  ])('%s at %j leaves %j', (key, before, after) => {
    const { editor } = mount(before.replace('|', ''));
    editor.focus();
    editor.setSelectionRange(before.indexOf('|'), before.indexOf('|'));
    fireEvent.keyDown(editor, { key });
    expect(`${editor.value} @${editor.selectionStart}`).toBe(`${after.replace('|', '')} @${after.indexOf('|')}`);
  });

  // The browser starts a selection at the first word, after the hidden mark of its line.
  it('leaves an empty box when everything that shows is deleted', () => {
    const { editor } = mount('# Plan\n- a');
    editor.focus();
    editor.setSelectionRange(2, 10);
    fireEvent(editor, new InputEvent('beforeinput', { inputType: 'deleteContentBackward', bubbles: true, cancelable: true }));
    expect(editor.value).toBe('');
  });

  it('selects the hidden marks too when it selects everything', () => {
    const { editor } = mount('# Plan\n- a');
    editor.focus();
    fireEvent.keyDown(editor, { key: 'a', metaKey: true });
    expect([editor.selectionStart, editor.selectionEnd]).toEqual([0, 10]);
  });

  it('copies the mark of the first line with several lines', () => {
    const { editor } = mount('- a\n- **b**');
    editor.focus();
    editor.setSelectionRange(2, 11);
    const setData = vi.fn();
    fireEvent.copy(editor, { clipboardData: { setData } });
    expect(setData).toHaveBeenCalledWith('text/plain', '- a\n- **b**');
  });
});
