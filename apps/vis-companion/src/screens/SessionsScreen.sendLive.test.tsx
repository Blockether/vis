// @vitest-environment jsdom
import { act, waitFor } from '@testing-library/react';
import { expect, it } from 'vitest';

import { draftMessageKey, writeDraftMessage } from '../lib/draft-messages';
import { GatewayClient } from '../lib/gateway';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';

const settle = (ms = 0) => new Promise((done) => setTimeout(done, ms));

const status = (sid: string) =>
  document
    .querySelector(`[data-session-id="${sid}"] [data-session-status]`)
    ?.getAttribute('title') ?? null;

// Regression, user report: a new session showed LIVE in the list only seconds after its
// first message. The gateway answers the message POST only after it starts the turn
// (about 2.5s on a cold session), and only a message with attachments told the list it
// was on its way. A list read during the POST also put the row back to idle.
it('shows a session LIVE as soon as its message is sent, through list reads', async () => {
  const view = renderSessionsScreen({
    machines: [{ label: 'laptop', sessions: [listSession({ id: 's1', title: 'New work' })] }],
  });
  const base = view.conns[0].url;
  const inner = globalThis.fetch;
  let accept: (response: Response) => void = () => {};
  globalThis.fetch = ((input: RequestInfo | URL, init?: RequestInit) => {
    const href = typeof input === 'string' ? input : input instanceof URL ? input.href : input.url;
    if (init?.method === 'POST' && new URL(href).pathname === '/v1/sessions/s1/turns')
      return new Promise<Response>((done) => {
        accept = done;
      });
    return inner(input, init);
  }) as typeof fetch;
  try {
    await waitFor(() => expect(document.querySelector('[data-session-id="s1"]')).not.toBeNull());
    expect(status('s1')).not.toBe('LIVE');

    let sent: Promise<unknown> = Promise.resolve();
    await act(async () => {
      sent = new GatewayClient(view.conns[0]).submitTurn('s1', 'First words');
    });
    await waitFor(() => expect(status('s1')).toBe('LIVE'));

    // The composer's draft changes while the POST is open, so the list reads again.
    // The gateway does not know the turn yet and answers the row idle.
    const key = draftMessageKey(base, 's1');
    await act(async () => writeDraftMessage(key, { text: 'more' }));
    await act(async () => writeDraftMessage(key, { text: '' }));
    await settle(60);
    expect(status('s1')).toBe('LIVE');

    // Accepted: the gateway owns the state again.
    view.setRows(0, [listSession({ id: 's1', title: 'New work', live: true, current_turn_id: 't1' })]);
    await act(async () => {
      accept(Response.json({ turn_id: 't1', session_id: 's1', status: 'running' }, { status: 202 }));
      await sent;
    });
    await settle(60);
    expect(status('s1')).toBe('LIVE');
  } finally {
    globalThis.fetch = inner;
    view.unmount();
    view.restore();
  }
});
