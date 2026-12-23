// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import type { ComposerEditorElement } from '../../components/ComposerEditor';
import { OpenPathContext } from '../../lib/open-path';
import { SessionLinksContext } from '../../lib/open-session';
import { LinkedSessionComposer } from './LinkedSessionComposer';

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
});

const attachment = {
  id: 'a', media_type: 'text/markdown', filename: 'report.md', size: 2,
  base64: 'data:text/markdown;base64,SGk=', previewUrl: 'data:text/markdown;base64,SGk=',
};

function setup(draft = '') {
  const props = { attachment, draft, busy: false, update: vi.fn(), remove: vi.fn(), send: vi.fn() };
  const view = render(<LinkedSessionComposer {...props} />);
  const editor = screen.getByRole('textbox', { name: 'Message to agent' }) as ComposerEditorElement;
  const submit = screen.getByRole('button', { name: 'Send to agent' }) as HTMLButtonElement;
  const remove = screen.getByRole('button', { name: 'Remove report.md' });
  return { props, view, editor, submit, remove };
}

it('restores a controlled draft and sends or removes only by explicit action', () => {
  const { props, view, editor, submit, remove } = setup('Saved');
  expect(editor.value).toBe('Saved');
  editor.textContent = 'New';
  fireEvent.input(editor);
  expect(props.update).toHaveBeenCalledWith('New');
  view.rerender(<LinkedSessionComposer {...props} draft="New" />);
  fireEvent.keyDown(editor, { key: 'Enter' });
  expect(props.send).not.toHaveBeenCalled();
  fireEvent.click(submit);
  expect(props.send).toHaveBeenCalledTimes(1);
  fireEvent.click(remove);
  expect(props.remove).toHaveBeenCalledOnce();
  view.rerender(<LinkedSessionComposer {...props} draft="Other" />);
  expect(editor.value).toBe('Other');
});

it('blocks busy edits, removal and submission', () => {
  const { props, view, editor, submit, remove } = setup('Saved');
  view.rerender(<LinkedSessionComposer {...props} busy />);
  expect(editor.disabled).toBe(true);
  expect(submit.disabled).toBe(true);
  fireEvent.click(remove);
  fireEvent.click(submit);
  fireEvent.paste(editor, { clipboardData: { getData: () => 'Busy' } });
  const setData = vi.fn();
  editor.setSelectionRange(0, 5);
  fireEvent.cut(editor, { clipboardData: { setData } });
  expect(setData).not.toHaveBeenCalled();
  expect(editor.value).toBe('Saved');
  expect(props.update).not.toHaveBeenCalled();
  expect(props.remove).not.toHaveBeenCalled();
  expect(props.send).not.toHaveBeenCalled();
});

it('rejects whitespace and edits over 2000 UTF-16 units without truncating', () => {
  const { props, view, editor, submit } = setup(' ');
  expect(submit.disabled).toBe(true);
  const limit = '😀'.repeat(1000);
  editor.textContent = limit + '!';
  fireEvent.input(editor);
  expect(editor.value).toBe(' ');
  expect(props.update).not.toHaveBeenCalled();
  expect(submit.disabled).toBe(true);
  editor.textContent = limit;
  fireEvent.input(editor);
  expect(props.update).toHaveBeenCalledWith(limit);
  view.rerender(<LinkedSessionComposer {...props} draft={limit} />);
  expect(submit.disabled).toBe(false);
});

it('pastes only plain text at the selection without title, session or file lookups', () => {
  const fetch = vi.fn();
  vi.stubGlobal('fetch', fetch);
  const open = vi.fn();
  const client = { session: vi.fn(), cachedSession: vi.fn(), cachedSessions: vi.fn() };
  const update = vi.fn();
  render(<SessionLinksContext.Provider value={client}>
    <OpenPathContext.Provider value={open}>
      <LinkedSessionComposer attachment={attachment} busy={false} draft="a b" update={update} remove={vi.fn()} send={vi.fn()} />
    </OpenPathContext.Provider>
  </SessionLinksContext.Provider>);
  const editor = screen.getByRole('textbox') as ComposerEditorElement;
  editor.focus();
  editor.setSelectionRange(2, 3);
  const url = 'https://example.com/report';
  const getData = vi.fn((format: string) => format === 'text/plain' ? url : '<img src="bad">');
  fireEvent.paste(editor, { clipboardData: { getData, types: ['text/plain', 'text/html'] } });
  expect(getData.mock.calls).toEqual([['text/plain']]);
  expect(update).toHaveBeenCalledWith('a ' + url);
  expect(fetch).not.toHaveBeenCalled();
  expect(fireEvent.drop(editor, { dataTransfer: { files: [] } })).toBe(false);
  editor.textContent = 'vis_session_id#8929d04d-39a6-423e-adff-a17c66f1a276 file:///private/report';
  fireEvent.input(editor);
  expect(client.cachedSession).not.toHaveBeenCalled();
  expect(client.session).not.toHaveBeenCalled();
  expect(open).not.toHaveBeenCalled();
});
