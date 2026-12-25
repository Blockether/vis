// @vitest-environment jsdom
import { fireEvent, screen, waitFor } from '@testing-library/react';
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
