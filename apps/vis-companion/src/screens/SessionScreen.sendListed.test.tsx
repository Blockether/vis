// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { gatewayCall } from '../test-gateway';

import { clearDraftMessage, dirtySessionIds, draftMessageKey } from '../lib/draft-messages';
import { GatewayClient } from '../lib/gateway';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

const BASE = 'http://gateway.example.com';

afterEach(() => {
  vi.unstubAllGlobals();
  clearDraftMessage(draftMessageKey(BASE, 's1'));
});

// Regression: in a new session, the first message made its row in the session
// list blink out and back. Send cleared the draft at once. The list then asked
// the gateway again without this session in `dirty=`, and the gateway hides an
// untitled session with no turns. The row came back when the turn started.
it('keeps a new session in the list overlay while its first message is sent', async () => {
  let answer: (value: Response) => void = () => {};
  vi.stubGlobal('fetch', vi.fn((url: string, init?: RequestInit) =>
    gatewayCall(url, init).route === 'submitTurn'
      ? new Promise<Response>((done) => { answer = done; })
      : Promise.resolve(new Response('{}'))));
  const client = new GatewayClient({ url: BASE });
  renderSessionScreen({
    session: sessionFixture({ id: 's1', title: '', status: 'idle', live: false, turn_count: 0 } as never),
    client: {
      submitTurn: client.submitTurn.bind(client),
    },
    subscriptions: {
      subscribeConnection: (on: (connected: boolean) => void) => {
        on(true);
        return () => {};
      },
    },
  });

  const box = await screen.findByLabelText('Message Vis');
  fireEvent.change(box, { target: { value: 'first words' } });
  await waitFor(() => expect(dirtySessionIds(BASE)).toEqual(['s1']));
  fireEvent.click(screen.getByRole('button', { name: 'Send message' }));

  // The composer is empty, but the gateway does not have the turn yet.
  await waitFor(() => expect((box as HTMLTextAreaElement).value).toBe(''));
  expect(dirtySessionIds(BASE)).toEqual(['s1']);
  expect(screen.getByRole('heading', { name: 'first words' })).toBeTruthy();

  // Once the gateway answers, it lists the session on its own.
  await act(async () => answer(Response.json({ turn_id: 'gw-1', status: 'running' }, { status: 202 })));
  await waitFor(() => expect(dirtySessionIds(BASE)).toEqual([]));
});
