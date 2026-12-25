// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { GatewayError } from '../lib/gateway';
import { clearDraftMessage, draftMessageKey } from '../lib/draft-messages';
import type { SseEvent } from '../lib/types';
import { attached } from '../lib/session-attached-fixture';
import { attachedTurn, renderSessionScreen, subscriptionHub } from './session-screen-harness';

const DRAFT = draftMessageKey('http://gateway.example.com', 's1');
const SILENT = 'gateway did not answer within 30s';

type Options = { idempotencyKey?: string };
type Answer = { turn_id: string; status: string };

const composer = () => screen.getByRole<HTMLTextAreaElement>('textbox', { name: 'Message Vis' });
const write = (text: string) => fireEvent.input(composer(), { target: { value: text } });
const press = () => fireEvent.click(screen.getByRole('button', { name: /^(Send|Queue) message$/ }));

/** A gateway that takes a message, but its answer can get lost. */
async function open(...answers: (Answer | 'lost')[]) {
  const hub = subscriptionHub();
  const keys: (string | undefined)[] = [];
  const submitTurn = vi.fn((_sid: string, _request: string, options: Options) => {
    keys.push(options.idempotencyKey);
    const answer = answers.shift();
    return !answer || answer === 'lost' ? Promise.reject(new GatewayError(0, SILENT)) : Promise.resolve(answer);
  });
  const mount = async () => {
    const view = renderSessionScreen({ client: { submitTurn }, subscriptions: { subscribeSession: hub.subscribeSession } });
    // The end of the first read clears an error.
    await act(() => new Promise((done) => { setTimeout(done, 20); }));
    return view;
  };
  const frame = (type: string, key: string | undefined, extra: object = {}) => act(async () => {
    hub.emit({ type, session_id: 's1', turn_id: 't1', request: 'Fix the bug', idempotency_key: key, ...extra } as SseEvent);
  });
  return { hub, keys, submitTurn, mount, frame, view: await mount() };
}

afterEach(() => { clearDraftMessage(DRAFT); });

describe('a message whose answer got lost', () => {
  it('keeps its key when the same message goes out again', async () => {
    const { keys } = await open('lost', { turn_id: 't1', status: 'running' });
    write('Fix the bug');
    press();
    await screen.findByText(SILENT);
    expect(composer().value).toBe('Fix the bug');
    press();
    await waitFor(() => expect(keys).toHaveLength(2));
    expect(keys[0]).toMatch(/^companion:/);
    expect(keys[1]).toBe(keys[0]);
  });

  it('gets a new key when the text changed', async () => {
    const { keys } = await open('lost', { turn_id: 't2', status: 'running' });
    write('Fix the bug');
    press();
    await screen.findByText(SILENT);
    write('Fix both bugs');
    press();
    await waitFor(() => expect(keys).toHaveLength(2));
    expect(keys[1]).not.toBe(keys[0]);
  });

  it('keeps its key when the session was left and opened again', async () => {
    const { keys, view, mount } = await open('lost', { turn_id: 't1', status: 'running' });
    write('Fix the bug');
    press();
    await screen.findByText(SILENT);
    view.unmount();
    await mount();
    await waitFor(() => expect(composer().value).toBe('Fix the bug'));
    press();
    await waitFor(() => expect(keys).toHaveLength(2));
    expect(keys[0]).toMatch(/^companion:/);
    expect(keys[1]).toBe(keys[0]);
  });

  it('leaves the message box when its turn shows up', async () => {
    const { keys, frame } = await open('lost', { turn_id: 't2', status: 'running' });
    write('Fix the bug');
    press();
    await screen.findByText(SILENT);
    await frame('turn.started', keys[0]);
    await waitFor(() => expect(composer().value).toBe(''));
    expect(screen.queryByText(SILENT)).toBeNull();
    // The same words are a new message now.
    await frame('turn.completed', keys[0], { status: 'completed', steps: [] });
    write('Fix the bug');
    press();
    await waitFor(() => expect(keys).toHaveLength(2));
    expect(keys[1]).not.toBe(keys[0]);
  });

  it('leaves the message box when a reconnect finds its turn', async () => {
    const { keys, hub } = await open('lost');
    write('Fix the bug');
    press();
    await screen.findByText(SILENT);
    await act(async () => hub.emit(attached('s1', {
      turn: attachedTurn('t1', [], { request: 'Fix the bug', idempotency_key: keys[0] }),
    })));
    await waitFor(() => expect(composer().value).toBe(''));
  });

  it('keeps words that the user changed', async () => {
    const { keys, frame } = await open('lost');
    write('Fix the bug');
    press();
    await screen.findByText(SILENT);
    write('Fix the bug and the test');
    await frame('turn.started', keys[0]);
    expect(composer().value).toBe('Fix the bug and the test');
  });

  it('does not come back when its turn already runs', async () => {
    const { submitTurn, frame } = await open();
    let lose = (_cause: unknown) => {};
    submitTurn.mockImplementation(() => new Promise((_done, reject) => { lose = reject; }));
    write('Fix the bug');
    press();
    await waitFor(() => expect(submitTurn).toHaveBeenCalled());
    await frame('turn.started', submitTurn.mock.calls[0]![2].idempotencyKey);
    await act(async () => lose(new GatewayError(0, SILENT)));
    expect(composer().value).toBe('');
    expect(screen.queryByText(SILENT)).toBeNull();
    expect(screen.getByRole('button', { name: /Stop/ })).toBeInTheDocument();
  });

  it('says so when the turn of the message has already ended', async () => {
    await open('lost', { turn_id: 't1', status: 'completed' });
    write('Fix the bug');
    press();
    await screen.findByText(SILENT);
    press();
    await screen.findByText('Vis already had this message.');
    expect(composer().value).toBe('');
    expect(screen.queryByRole('button', { name: /Stop/ })).toBeNull();
  });
});

it('keeps a message that fails after its session was left', async () => {
  const { submitTurn, view, mount } = await open();
  let lose = (_cause: unknown) => {};
  submitTurn.mockImplementation(() => new Promise((_done, reject) => { lose = reject; }));
  write('Fix the bug');
  press();
  await waitFor(() => expect(submitTurn).toHaveBeenCalled());
  view.unmount();
  await act(async () => lose(new GatewayError(0, SILENT)));
  await mount();
  await waitFor(() => expect(composer().value).toBe('Fix the bug'));
});
