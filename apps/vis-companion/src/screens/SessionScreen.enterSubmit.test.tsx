// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { pointing } from '../test-pointer';
import { renderSessionScreen } from './session-screen-harness';

afterEach(() => {
  vi.restoreAllMocks();
});

// Regression, user report (paraphrased: in the app Enter should send the message
// and Shift+Enter should make the new line): whether Return submitted was decided
// by the PLATFORM, so every native build typed a new line on Return even with a
// keyboard folded onto the tablet, and the send button was the only way out.
describe('Return in the composer', () => {
  it('sends where a fine pointer says a keyboard came with it', async () => {
    pointing('fine');
    const submitTurn = vi.fn(() => Promise.resolve(null));
    renderSessionScreen({ client: { submitTurn } });
    const composer = await screen.findByLabelText('Message Vis');

    fireEvent.change(composer, { target: { value: 'Second paragraph' } });
    fireEvent.keyDown(composer, { key: 'Enter', shiftKey: true });

    expect(submitTurn).not.toHaveBeenCalled();

    fireEvent.keyDown(composer, { key: 'Enter' });

    await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(1));
  });

  it('types the new line under a thumb, which has no Shift to hold', async () => {
    pointing('coarse');
    const submitTurn = vi.fn(() => Promise.resolve(null));
    renderSessionScreen({ client: { submitTurn } });
    const composer = await screen.findByLabelText('Message Vis');

    fireEvent.change(composer, { target: { value: 'First paragraph' } });
    const typed = fireEvent.keyDown(composer, { key: 'Enter' });

    expect(typed).toBe(true);
    expect(submitTurn).not.toHaveBeenCalled();
  });
});

it.each(['ctrlKey', 'metaKey'])('allows %s+Enter on a touch device', async (modifier) => {
  pointing('coarse');
  const submitTurn = vi.fn(() => Promise.resolve(null));
  renderSessionScreen({client: {submitTurn}});
  const field = await screen.findByLabelText('Message Vis');
  fireEvent.change(field, {target: {value: 'Two lines\nhere'}});
  fireEvent.keyDown(field, {key: 'Enter', [modifier]: true});
  await waitFor(() => expect(submitTurn).toHaveBeenCalledOnce());
});

it('leaves composition and modified line breaks to the editor', async () => {
  pointing('fine');
  const submitTurn = vi.fn(() => Promise.resolve(null));
  renderSessionScreen({client: {submitTurn}});
  const field = await screen.findByLabelText('Message Vis');
  fireEvent.change(field, {target: {value: 'Text'}});
  for (const modifiers of [{isComposing: true}, {keyCode: 229}, {shiftKey: true}, {altKey: true}]) {
    expect(fireEvent.keyDown(field, {key: 'Enter', ...modifiers})).toBe(true);
  }
  expect(submitTurn).not.toHaveBeenCalled();
});

// User request: send into the running turn at once, by a held button or a key.
describe('sending into the running turn', () => {
  const during = async (text = 'Second') => {
    const submitTurn = vi.fn()
      .mockResolvedValueOnce({ turn_id: 't1', status: 'running' })
      .mockResolvedValue({ turn_id: 't2', status: 'queued' });
    const markQueuedTurn = vi.fn(() => Promise.resolve(null));
    renderSessionScreen({ client: { submitTurn, markQueuedTurn } });
    const field = await screen.findByLabelText('Message Vis');
    fireEvent.change(field, { target: { value: 'First' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    const button = await screen.findByRole('button', { name: 'Queue message' });
    await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(1));
    fireEvent.change(field, { target: { value: text } });
    return { field, button, submitTurn, markQueuedTurn };
  };
  const touch = (button: HTMLElement, type: string) =>
    fireEvent(button, new MouseEvent(type, { bubbles: true, cancelable: true, button: 0 }));
  const pause = (ms: number) => act(() => new Promise((done) => { setTimeout(done, ms); }));

  it.each(['ctrlKey', 'metaKey'])('steers with %s+Enter', async (modifier) => {
    pointing('fine');
    const { field, submitTurn, markQueuedTurn } = await during();
    fireEvent.keyDown(field, { key: 'Enter', [modifier]: true });
    await waitFor(() => expect(markQueuedTurn).toHaveBeenCalledWith('s1', 't2', 'next_iteration'));
    expect(submitTurn).toHaveBeenCalledTimes(2);
  });

  it('steers once when the send button is held', async () => {
    pointing('coarse');
    const { button, submitTurn, markQueuedTurn } = await during();
    touch(button, 'pointerdown');
    await waitFor(() => expect(markQueuedTurn).toHaveBeenCalledWith('s1', 't2', 'next_iteration'));
    touch(button, 'pointerup');
    fireEvent.click(button);
    await pause(20);
    expect(submitTurn).toHaveBeenCalledTimes(2);
  });

  it('still queues with a tap and with Enter alone', async () => {
    pointing('fine');
    const { field, button, submitTurn, markQueuedTurn } = await during();
    touch(button, 'pointerdown');
    touch(button, 'pointerup');
    await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(2));
    fireEvent.change(field, { target: { value: 'Third' } });
    fireEvent.keyDown(field, { key: 'Enter' });
    await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(3));
    await pause(600);
    expect(submitTurn).toHaveBeenCalledTimes(3);
    expect(markQueuedTurn).not.toHaveBeenCalled();
  });

  it('leaves a command in the queue, because it needs its own turn', async () => {
    pointing('fine');
    const { field, submitTurn, markQueuedTurn } = await during('!ls');
    fireEvent.keyDown(field, { key: 'Enter', ctrlKey: true });
    await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(2));
    await pause(20);
    expect(markQueuedTurn).not.toHaveBeenCalled();
  });
});
