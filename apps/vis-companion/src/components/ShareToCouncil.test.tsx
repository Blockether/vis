// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const signIn = vi.hoisted(() => vi.fn());
const pinned = vi.hoisted(() => vi.fn());
vi.mock('../lib/identity-attach', () => ({ loadSigner: vi.fn(async () => ({})) }));
vi.mock('../lib/identity-client', () => ({
  Refused: class Refused extends Error {}, signIn, pinnedGateway: pinned,
}));
import { Refused } from '../lib/identity-client';
import { ShareToCouncil } from './ShareToCouncil';

const bob = 'b'.repeat(64);
const answer = 'Our report says 35.';

function gateway(replies: Record<string, unknown> = {}) {
  const all: Record<string, unknown> = {
    people: { people: [{ human: bob, name: 'Bob', role: 'Member' }] },
    council: { links: [{ session: 's1', human: bob }, { session: 's2', human: bob }] },
    'council/prepare': { ticket: 't', file: { name: 'result.md', media_type: 'text/markdown', text: answer } },
    'council/share': { sent: true },
    'council/discard': { sent: false },
    ...replies,
  };
  const call = vi.fn(async (operation: string, body: { session?: string }) => {
    // Only the first link is joined.
    if (operation === 'council/files' && body.session === 's1') return { files: [] };
    if (!(operation in all)) throw new Refused();
    return all[operation];
  });
  signIn.mockResolvedValue(call);
  return call;
}
const sent = (call: ReturnType<typeof gateway>, operation: string) => call.mock.calls.filter(([name]) => name === operation);
const open = () => fireEvent.click(screen.getByRole('button', { name: 'Share to Council' }));

beforeEach(() => pinned.mockReturnValue(new Uint8Array(32)));
afterEach(() => { cleanup(); vi.clearAllMocks(); });

it('sends only the previewed answer after a confirmation', async () => {
  const call = gateway();
  render(<ShareToCouncil text={answer} base={location.origin} />);
  expect(signIn).not.toHaveBeenCalled();
  open();
  fireEvent.click(await screen.findByRole('button', { name: 'Bob' }));
  expect(await screen.findByLabelText('Preview')).toHaveTextContent(answer);
  expect(sent(call, 'council/share')).toEqual([]);
  fireEvent.click(screen.getByRole('button', { name: 'Send to Bob' }));
  await waitFor(() => expect(screen.getByRole('status')).toHaveTextContent('Sent to Bob'));
  expect(sent(call, 'council/prepare')).toEqual([['council/prepare', { session: 's1', text: answer }]]);
  expect(sent(call, 'council/share')).toEqual([['council/share', { session: 's1', ticket: 't' }]]);
});

it('discards the prepared copy when the dialog closes', async () => {
  const call = gateway();
  render(<ShareToCouncil text={answer} base={location.origin} />);
  open();
  fireEvent.click(await screen.findByRole('button', { name: 'Bob' }));
  await screen.findByLabelText('Preview');
  fireEvent.click(screen.getByRole('button', { name: 'Close Share to Council' }));
  await waitFor(() => expect(sent(call, 'council/discard')).toEqual([['council/discard', { session: 's1', ticket: 't' }]]));
  expect(sent(call, 'council/share')).toEqual([]);
  expect(screen.queryByLabelText('Preview')).toBeNull();
});

it('needs a new preview after a failed send', async () => {
  const call = gateway();
  render(<ShareToCouncil text={answer} base={location.origin} />);
  open();
  fireEvent.click(await screen.findByRole('button', { name: 'Bob' }));
  call.mockRejectedValueOnce(new Error('offline'));
  fireEvent.click(await screen.findByRole('button', { name: 'Send to Bob' }));
  expect(await screen.findByText('Could not confirm the send. Choose the person again.')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Send to Bob' })).toBeNull();
});

it('tells people with one name and several Councils apart', async () => {
  const other = 'c'.repeat(64);
  const call = gateway({
    people: { people: [{ human: bob, name: 'Bob', role: 'Member' }, { human: other, name: 'Bob', role: 'Member' }] },
    council: { links: [{ session: 's1', human: bob }, { session: 's2', human: other }, { session: 's3', human: other }] },
    'council/files': { files: [] },
  });
  render(<ShareToCouncil text={answer} base={location.origin} />);
  open();
  expect(await screen.findByRole('button', { name: 'Bob · bbbbbbbb' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'Bob · cccccccc · Council 1' })).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Bob · cccccccc · Council 2' }));
  expect(await screen.findByRole('button', { name: 'Send to Bob · cccccccc · Council 2' })).toBeVisible();
  expect(sent(call, 'council/prepare')).toEqual([['council/prepare', { session: 's3', text: answer }]]);
});

it('says what to do without a joined Council', async () => {
  gateway({ council: { links: [] } });
  render(<ShareToCouncil text={answer} base={location.origin} />);
  open();
  expect(await screen.findByText('No joined Council yet. Accept an invitation in People first.')).toBeVisible();
});

it('is only offered for the signed-in gateway of this page', () => {
  const view = render(<ShareToCouncil text={answer} base="https://other.example" />);
  expect(screen.queryByRole('button')).toBeNull();
  pinned.mockReturnValue(null);
  view.rerender(<ShareToCouncil text={answer} base={location.origin} />);
  expect(screen.queryByRole('button')).toBeNull();
});
