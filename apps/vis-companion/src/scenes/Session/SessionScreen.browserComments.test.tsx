// @vitest-environment jsdom
import { fireEvent, renderHook, screen } from '@testing-library/react';
import { expect, it } from 'vitest';
import { describe } from '@/components/BrowserComments/feedback';
import { browserScope } from '@/lib/browser-profile';
import { draftMessageKey, writeDraftMessage } from '@/lib/draft-messages';
import { designAnnotation } from '@/lib/paste';
import { useVisitState } from '@/lib/review-memory';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

const base = 'http://gateway.example.com';

function withChip(sid: string) {
  const paste = designAnnotation('Browser feedback\n- "https://untrusted.test/" "Save" "button"', 'Save', 'Browser');
  writeDraftMessage(draftMessageKey(base, sid), { text: paste.token, pastes: [paste] });
  renderSessionScreen({ session: sessionFixture({ id: sid }) });
  return paste;
}

it('opens the Browser tab with saved comments without following links from the chip', async () => {
  const sid = 'browser-review-chip';
  const scope = browserScope(base, sid, []);
  const storage = JSON.stringify(['workspace', scope, sid]);
  const tabs = [{ id: 'one', kind: 'browser' }, { id: 'two', kind: 'browser' }];
  localStorage.setItem(storage, JSON.stringify({ tree: { id: 'main', active: 'one', tabs }, focus: 'main', available: 'browser' }));
  const key = JSON.stringify(['browser', scope, sid, 'two']);
  const note = { id: 'aaaaaaaaaaaa', number: 1, label: 'Save', url: 'https://example.test/', path: 'button', comment: 'Change this' };
  renderHook(() => useVisitState(key, note.url));
  renderHook(() => useVisitState(key + ':comments', [note]));
  const chip = designAnnotation(describe(note), '1 Change this', 'Browser', note.id);
  writeDraftMessage(draftMessageKey(base, sid), { text: chip.token, pastes: [chip] });
  renderSessionScreen({ session: sessionFixture({ id: sid }) });
  fireEvent.click(await screen.findByTitle('Browser · 1 Change this'));
  expect(await screen.findByLabelText('Comment')).toHaveValue('Change this');
  const page = await screen.findByTitle('Browser page');
  expect(page).toHaveAttribute('src', note.url);
  fireEvent.load(page);
  expect(screen.getByLabelText('Comment')).toHaveValue('Change this');
  expect(screen.queryByRole('button', { name: 'Accept' })).toBeNull();
  expect(screen.getByLabelText('Message Vis')).toHaveValue(chip.token);
  fireEvent.change(screen.getByLabelText('Comment'), { target: { value: 'New comment' } });
  fireEvent.click(screen.getByRole('button', { name: 'Save comment' }));
  expect(await screen.findByTitle('Browser · 1 New comment')).toBeVisible();
  expect(screen.queryByTitle('Browser · 1 Change this')).toBeNull();
});

it('keeps an orphaned Browser chip editable as text', async () => {
  const chip = withChip('browser-orphaned-chip');
  fireEvent.click(await screen.findByTitle('Browser · Save'));
  expect(await screen.findByRole('textbox', { name: 'Browser · Save' })).toHaveValue(chip.content);
  expect(screen.queryByTitle('Browser page')).toBeNull();
});

it('matches the saved selectors when tabs share the same label', async () => {
  const sid = 'browser-review-duplicate';
  const scope = browserScope(base, sid, []);
  const storage = JSON.stringify(['workspace', scope, sid]);
  const tabs = [{ id: 'one', kind: 'browser' }, { id: 'two', kind: 'browser' }];
  localStorage.setItem(storage, JSON.stringify({ tree: { id: 'main', active: 'one', tabs }, focus: 'main', available: 'browser' }));
  const paste = designAnnotation('Browser feedback\n- "https://example.test/" "Save" "button#two"\n  Comment: "two"', 'Save', 'Browser');
  for (const id of ['one', 'two']) {
    const key = JSON.stringify(['browser', scope, sid, id]);
    renderHook(() => useVisitState(key + ':comments', [
      { id: id === 'two' ? paste.id : id, number: 1, label: 'Save', url: 'https://example.test/', path: 'button#' + id, comment: id },
    ]));
  }
  writeDraftMessage(draftMessageKey(base, sid), { text: paste.token, pastes: [paste] });
  renderSessionScreen({ session: sessionFixture({ id: sid }) });
  fireEvent.click(await screen.findByTitle('Browser · Save'));
  expect(await screen.findByLabelText('Comment')).toHaveValue('two');
});
