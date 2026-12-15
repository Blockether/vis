// @vitest-environment jsdom
import { act, fireEvent, render } from '@testing-library/react';
import { useRef } from 'react';
import { describe, expect, it, vi } from 'vitest';

import { ComposerEditor, type ComposerEditorElement } from './ComposerEditor';
import type { ComposerMark } from './ComposerMarks';

const commands = { openPaste: () => {}, removePaste: () => {}, editAttachment: () => {}, removeAttachment: () => {} };
const image: ComposerMark = { token: '[IMAGE #1]', name: 'image.png', kind: 'image', id: 'a', src: '' };

const chips: ComposerMark[] = [image, { kind: 'paste', token: '[Pasted #1]', id: 1, name: 'paste' }];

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
  // User report: the chip was drawn over the marker's unseen characters, so a long
  // marker left a gap and a wide chip covered the words beside it.
  it('puts the chip in the text in place of its marker', () => {
    const { editor, getByRole } = mount('see [IMAGE #1] here');
    const [before, chip, after] = [...editor.childNodes];
    expect(editor.childNodes).toHaveLength(3);
    expect(before.textContent).toBe('see ');
    expect((chip as HTMLElement).dataset.mark).toBe('[IMAGE #1]');
    expect(chip.contains(getByRole('button', { name: 'Open image.png full screen' }))).toBe(true);
    expect(after.textContent).toBe(' here');
    expect(editor.textContent).not.toContain('[IMAGE');
    expect(editor.value).toBe('see [IMAGE #1] here');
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
    expect(stop).toBe(chip.nextSibling);
    stop.appendChild(document.createTextNode('.'));
    document.getSelection()!.collapse(stop, 1);
    fireEvent.input(editor);
    expect(editor.value).toBe(`${mark.token}.`);
    expect(editor.selectionStart).toBe(mark.token.length + 1);
    expect(chip.classList.contains('pr-[1ch]')).toBe(false);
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

  it.each(['', '[IMAGE #1]', 'line\n'])('ignores a browser filler break after deleting text before a chip (%s)', (prefix) => {
    const { editor } = mount(`${prefix}x[Pasted #1]`, { marks: chips });
    editor.focus();
    const chip = editor.querySelector('[data-mark="[Pasted #1]"]')!;
    const text = chip.previousSibling as Text;
    text.deleteData(text.length - 1, 1);
    const filler = document.createElement('br');
    editor.insertBefore(filler, chip);
    document.getSelection()!.collapse(editor, Array.from(editor.childNodes).indexOf(filler));
    fireEvent.input(editor, { inputType: 'deleteContentBackward' });
    expect(editor.value).toBe(`${prefix}[Pasted #1]`);
    expect(editor.selectionStart).toBe(prefix.length);
  });

  it('restores the caret before the chip when deletion leaves a filler after a newline', () => {
    const { editor } = mount('line\nx[IMAGE #1]');
    editor.focus();
    const text = editor.firstChild as Text;
    text.deleteData(text.length - 1, 1);
    const filler = document.createElement('br');
    editor.insertBefore(filler, text.nextSibling);
    // Chromium can move the native selection past the chip.
    document.getSelection()!.collapse(editor, 3);
    fireEvent.input(editor, { inputType: 'deleteContentBackward' });
    expect(editor.value).toBe('line\n[IMAGE #1]');
    expect(editor.selectionStart).toBe(5);
  });

  it('pastes over a selected chip without a native filler line break', () => {
    const { editor } = mount('[IMAGE #1][Pasted #1]', { marks: chips });
    editor.focus();
    editor.setSelectionRange(0, image.token.length);
    Object.defineProperty(document, 'execCommand', { configurable: true, value: () => true });
    try {
      fireEvent.paste(editor, { clipboardData: { files: [], getData: () => 'abc' } });
      expect(editor.value).toBe('abc[Pasted #1]');
      expect(editor.selectionStart).toBe(3);
    } finally {
      Reflect.deleteProperty(document, 'execCommand');
    }
  });

  it('keeps an editable gap between adjacent chips through typing and movement', () => {
    const { editor } = mount('[IMAGE #1][Pasted #1]', { marks: chips });
    editor.focus();
    fireEvent.keyDown(editor, { key: 'ArrowLeft' });
    const stop = document.getSelection()!.anchorNode!;
    expect(stop).toBe(editor.querySelector('[data-mark]')!.nextSibling);
    stop.appendChild(document.createTextNode('  ą'));
    document.getSelection()!.collapse(stop, 1);
    fireEvent.input(editor);
    expect(editor.value).toBe('[IMAGE #1]  ą[Pasted #1]');
    expect(editor.selectionStart).toBe(image.token.length + 3);
    fireEvent.keyDown(editor, { key: 'ArrowRight' });
    expect(editor.selectionStart).toBe(editor.textLength);
  });

  it.each(['deleteContentBackward', 'deleteContentForward'])('deletes only the adjacent chip on %s', (inputType) => {
    const { editor } = mount('[IMAGE #1][Pasted #1]', { marks: chips });
    editor.focus();
    editor.setSelectionRange(image.token.length, image.token.length);
    fireEvent(editor, new InputEvent('beforeinput', { cancelable: true, inputType }));
    const backward = inputType === 'deleteContentBackward';
    expect(editor.value).toBe(backward ? '[Pasted #1]' : image.token);
    expect(editor.selectionStart).toBe(backward ? 0 : image.token.length);
  });

  it('extends and retracts a selection across adjacent chips and replaces just the selection', () => {
    const { editor } = mount('[IMAGE #1][Pasted #1]', { marks: chips });
    editor.focus();
    for (const key of ['ArrowLeft', 'ArrowLeft', 'ArrowRight']) fireEvent.keyDown(editor, { key, shiftKey: true });
    expect(editor.selectionStart).toBe(image.token.length);
    expect(editor.selectionEnd).toBe(editor.textLength);
    fireEvent(editor, new InputEvent('beforeinput', { cancelable: true, inputType: 'insertText', data: 'x' }));
    expect(editor.value).toBe('[IMAGE #1]x');
    expect(editor.selectionStart).toBe(editor.textLength);
  });

  it('leaves text, selections and modified arrows to the browser', () => {
    const { editor } = mount('a[IMAGE #1]b');
    editor.focus();
    editor.setSelectionRange(1, 1);
    expect(fireEvent.keyDown(editor, { key: 'ArrowLeft' })).toBe(true);
    expect(fireEvent.keyDown(editor, { key: 'ArrowRight', altKey: true })).toBe(true);
    editor.setSelectionRange(1, 2 + image.token.length);
    expect(fireEvent.keyDown(editor, { key: 'ArrowRight' })).toBe(true);
  });

  it('reserves one space after a chip unless the text already supplies it', () => {
    const { editor } = mount(image.token);
    const chip = editor.querySelector('[data-mark]')!;
    expect(chip.classList.contains('pr-[1ch]')).toBe(true);
    act(() => {
      editor.value = `${image.token} next`;
    });
    expect(chip.classList.contains('pr-[1ch]')).toBe(false);
  });

  it('keeps the caret off the middle of a marker', () => {
    const { editor } = mount('see [IMAGE #1] here');
    editor.focus();
    editor.setSelectionRange(14, 14);
    expect(editor.selectionStart).toBe(14);
    const selection = document.getSelection()!;
    expect(selection.anchorNode?.textContent).toBe(' here');
    editor.setSelectionRange(6, 6);
    document.getSelection()!.setBaseAndExtent(editor, 1, editor, 1);
    expect(editor.selectionStart).toBe(4);
  });

  it('turns a marker into its chip once the chip is known', () => {
    const { editor, rerender } = mount('a [IMAGE #1]', { marks: [] });
    expect(editor.querySelector('[data-mark]')).toBeNull();
    act(() => rerender(<Composer marks={[image]} />));
    expect(editor.querySelector('[data-mark]')).not.toBeNull();
    expect(editor.value).toBe('a [IMAGE #1]');
  });

  it.each(['insertParagraph', 'insertLineBreak'])('keeps two %s breaks after an image at the caret', (inputType) => {
    const { editor } = mount('[IMAGE #1] text');
    editor.focus();
    editor.setSelectionRange(13, 13);
    // Native insertText can split the editable into blocks and reset the selection.
    const native = vi.fn(() => true);
    Object.defineProperty(document, 'execCommand', { configurable: true, value: native });
    try {
      for (let i = 0; i < 2; i++) {
        fireEvent(editor, new InputEvent('beforeinput', { bubbles: true, cancelable: true, inputType }));
      }
      expect(editor.value).toBe('[IMAGE #1] te\n\nxt');
      expect(editor.selectionStart).toBe(15);
      expect(editor.selectionEnd).toBe(15);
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
    const { editor } = mount('a [IMAGE #1]');
    const bold = document.createElement('b');
    bold.textContent = ' bold';
    editor.append(bold);
    fireEvent.input(editor);
    expect(editor.querySelector('b')).toBeNull();
    expect(editor.value).toBe('a [IMAGE #1] bold');
    expect(editor.querySelector('[data-mark]')).not.toBeNull();
  });

  it('pastes plain text at the caret', () => {
    const { editor } = mount('ab');
    editor.focus();
    editor.setSelectionRange(1, 1);
    fireEvent.paste(editor, { clipboardData: { files: [], getData: () => '<x>\r\n' } });
    expect(editor.value).toBe('a<x>\nb');
    expect(editor.selectionStart).toBe(5);
  });
});
