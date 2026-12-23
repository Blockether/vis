// @vitest-environment jsdom
import { act, fireEvent, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { renderApp, sessionArrived } from './app-harness';
import { drag } from './lib/pull-to-search.fixture';
import { listSession } from './screens/sessions-screen-harness';

vi.mock('./lib/host', async (original) => ({
  ...await original<typeof import('./lib/host')>(),
  shellHost: () => 'native',
}));

it('keeps the session, history and draft when swiping the title in either direction', async () => {
  window.location.hash = '';
  const view = renderApp({ machines: [{ sessions: [
    listSession({ id: 'old', title: 'Older', modified_at: Date.parse('2026-01-01T00:00:00Z') }),
    listSession({ id: 'middle', title: 'Middle', modified_at: Date.parse('2026-01-01T12:00:00Z') }),
    listSession({ id: 'new', title: 'Newer', modified_at: Date.parse('2026-01-02T00:00:00Z') }),
  ] }] });
  const swipe = (dx: number) => act(() => drag(document.querySelector('[data-session-header] h1')!,
    { x: 180, y: 40 }, [{ x: 180 + dx, y: 40 }]));
  try {
    fireEvent.click(await screen.findByText('Middle'));
    const composer = await screen.findByLabelText('Message Vis');
    await sessionArrived();
    fireEvent.input(composer, { target: { value: 'keep this' } });
    const entries = history.length;
    const route = location.hash;
    for (const dx of [-100, 100]) {
      swipe(dx);
      expect(location.hash).toBe(route);
      expect(history.length).toBe(entries);
      expect((screen.getByLabelText('Message Vis') as HTMLTextAreaElement).value).toBe('keep this');
    }
  } finally {
    view.restore();
  }
});
