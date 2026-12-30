// @vitest-environment jsdom
import { act, fireEvent, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import {
  ConversationComposerSend,
  ConversationComposerActions,
  ConversationComposerBody,
  ConversationComposer,
} from './ConversationComposer';

it('keeps focus on the draft when the card or send control is pressed', () => {
  const { container } = render(
    <ConversationComposer>
      <ConversationComposerBody
        editor={<textarea aria-label="Message" />}
        actions={<ConversationComposerActions><ConversationComposerSend label="Send" onSend={() => {}} /></ConversationComposerActions>}
      />
    </ConversationComposer>,
  );
  const draft = screen.getByRole('textbox', { name: 'Message' });
  const card = container.querySelector('[data-composer-card]')!;
  expect(fireEvent.mouseDown(draft)).toBe(true);
  expect(fireEvent.mouseDown(card)).toBe(false);
  expect(fireEvent.mouseDown(screen.getByRole('button', { name: 'Send' }))).toBe(false);
});

it('uses the surrounding form for submit and respects the disabled state', () => {
  const submit = vi.fn();
  const form = (disabled: boolean) => (
    <form onSubmit={event => { event.preventDefault(); submit(); }}>
      <ConversationComposerSend type="submit" label="Send" disabled={disabled} />
    </form>
  );
  const { rerender } = render(form(true));
  fireEvent.click(screen.getByRole('button', { name: 'Send' }));
  expect(submit).not.toHaveBeenCalled();
  rerender(form(false));
  fireEvent.click(screen.getByRole('button', { name: 'Send' }));
  expect(submit).toHaveBeenCalledTimes(1);
});

it('holds to send now without also queueing on release', () => {
  vi.useFakeTimers();
  try {
    const queue = vi.fn();
    const sendNow = vi.fn();
    render(<ConversationComposerSend label="Queue message" onSend={queue} onHold={sendNow} />);
    const button = screen.getByRole('button', { name: 'Queue message' });
    const finger = (type: string) => Object.assign(new MouseEvent(type, { bubbles: true }), { pointerType: 'touch' });
    fireEvent(button, finger('pointerdown'));
    act(() => { vi.advanceTimersByTime(600); });
    fireEvent(button, finger('pointerup'));
    fireEvent.click(button);
    expect(sendNow).toHaveBeenCalledTimes(1);
    expect(queue).not.toHaveBeenCalled();
  } finally {
    vi.runOnlyPendingTimers();
    vi.useRealTimers();
  }
});
