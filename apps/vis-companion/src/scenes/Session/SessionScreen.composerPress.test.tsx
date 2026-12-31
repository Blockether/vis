// @vitest-environment jsdom
import { useState } from 'react';
import { describe, expect, it, vi } from 'vitest';
import { fireEvent, render, screen, waitFor, within } from '@testing-library/react';

import { Dialog } from '@/components/Dialog/Dialog';
import { Button } from '@/components/Button/Button';
import { renderSessionScreen } from './session-screen-harness';

/**
 * ONE FINGER on a control: down and up on the same spot, and NO `click` — what
 * iOS hands the page when its synthetic-click path drops the tap. jsdom carries
 * no `PointerEvent`, and a `MouseEvent` under that type name has the button and
 * the coordinates the handler reads.
 */
const tap = (element: Element, at = { x: 0, y: 0 }) => {
  const finger = (type: string) =>
    new MouseEvent(type, { bubbles: true, clientX: at.x, clientY: at.y });
  fireEvent(element, finger('pointerdown'));
  fireEvent(element, finger('pointerup'));
};

// Regression, reported from a phone: "in a new session sending the request
// breaks — I have to tap the top so the keyboard hides, and only then does
// pressing send work". The composer stood above the keyboard the whole time and
// nothing was ever POSTed: the send waited for a `click`, and iOS builds that
// click itself from the touch, which it may decide was a hover instead.
describe('the send button under a finger', () => {
  it('sends on a tap that never becomes a click', async () => {
    // A successful submission must appear in the transcript, not be found in
    // the textarea's reset text after a malformed response restores the draft.
    const submitTurn = vi.fn(() => Promise.resolve({ turn_id: 'sent-by-tap', status: 'running' }));
    renderSessionScreen({ client: { submitTurn } });

    const box = await screen.findByLabelText('Message Vis');
    fireEvent.change(box, { target: { value: 'run the tests' } });
    tap(screen.getByRole('button', { name: 'Send message' }));

    await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(1));
    expect(
      await within(screen.getByRole('region', { name: 'Transcript' })).findByText('run the tests'),
    ).toBeInTheDocument();
    expect(box).toHaveValue('');
  });

  // Regression, WebKit issue #164077: an iOS autocorrection could update the
  // textarea without notifying React before the send press.
  it('sends the text committed by iOS before React state catches up', async () => {
    const submitTurn = vi.fn(() => Promise.resolve(null));
    renderSessionScreen({ client: { submitTurn } });

    const box = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
    fireEvent.change(box, { target: { value: 'To będzie dlugie zdanie' } });
    box.value = 'To będzie długie zdanie?';
    tap(screen.getByRole('button', { name: 'Send message' }));

    await waitFor(() =>
      expect(submitTurn).toHaveBeenCalledWith(
        expect.any(String),
        'To będzie długie zdanie?',
        expect.any(Object),
      ),
    );
  });
});

describe('a press beside the send button', () => {
  it('keeps the draft focused, so the keyboard stays up', async () => {
    renderSessionScreen();
    await screen.findByLabelText('Message Vis');
    const row = screen.getByRole('button', { name: 'Send message' }).parentElement!;

    expect(fireEvent.mouseDown(row)).toBe(false);
  });

  // User report: Send sometimes only closed the keyboard. The tap landed on the card around the row.
  it('keeps the draft focused on the padding of the card, and leaves the draft its own press', async () => {
    renderSessionScreen();
    const box = await screen.findByLabelText('Message Vis');
    const card = box.closest('[data-composer-card]')!;

    expect(fireEvent.mouseDown(card)).toBe(false);
    expect(fireEvent.mouseDown(box)).toBe(true);
  });
});

describe("the composer's own press", () => {
  const button = (props: Exclude<Parameters<typeof Button>[0], { copy: unknown }> = {}) => {
    render(
      <Button variant="composer" aria-label="Send message" {...props}>
        {'\u2191'}
      </Button>,
    );
    return screen.getByRole('button', { name: 'Send message' });
  };

  it('acts once when the click DOES arrive after the same tap', () => {
    const press = vi.fn();
    const send = button({ onClick: press });

    tap(send);
    fireEvent.click(send);

    expect(press).toHaveBeenCalledTimes(1);
  });

  it('does nothing when the finger slid off before it lifted', () => {
    const press = vi.fn();

    tap(button({ onClick: press }), { x: 999, y: 999 });

    expect(press).not.toHaveBeenCalled();
  });

  // Regression, user report: Send sometimes did not send at once. The glyph is the box of
  // the button, and its 44px touch target reaches outside that box.
  it('sends a release on the touch target around the glyph', () => {
    const press = vi.fn();
    const send = button({ onClick: press });
    vi.spyOn(send, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 20, 20));
    // jsdom has no layout: the browser names the button for a point on its pseudo-element.
    document.elementFromPoint = () => send;
    try {
      tap(send, { x: 30, y: 10 });
    } finally {
      Reflect.deleteProperty(document, 'elementFromPoint');
    }

    expect(press).toHaveBeenCalledTimes(1);
  });

  // User report: Send sometimes only closed the keyboard. A thumb rolls a few pixels as it lifts.
  it.each([
    { name: 'sends when the finger rolls just off the target', x: 52, presses: 1 },
    { name: 'does not send when the finger slides away', x: 90, presses: 0 },
  ])('$name', ({ x, presses }) => {
    const press = vi.fn();
    const send = button({ onClick: press });
    vi.spyOn(send, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 44, 44));
    const finger = (type: string, clientX: number) => fireEvent(send, Object.assign(
      new MouseEvent(type, { bubbles: true, clientX, clientY: 20 }), { pointerType: 'touch' }));

    finger('pointerdown', 43);
    finger('pointerup', x);

    expect(press).toHaveBeenCalledTimes(presses);
  });

  it('stays silent while it is disabled', () => {
    const press = vi.fn();
    const send = button({ onClick: press, disabled: true });

    tap(send);
    fireEvent.click(send);

    expect(press).not.toHaveBeenCalled();
  });

  it('still hands the press-and-hold both halves of the gesture', () => {
    const held: string[] = [];
    const send = button({
      onPointerDown: () => held.push('down'),
      onPointerUp: () => held.push('up'),
      onClick: () => held.push('press'),
    });

    tap(send);

    expect(held).toEqual(['down', 'up', 'press']);
  });
});

// Regression, issue #boox-settings: the settings sheet opened on pointer-up, then
// its newly-mounted scrim received the synthetic click and immediately dismissed it.
describe('a modal opened by a touch', () => {
  function OpeningButton() {
    const [isOpen, setIsOpen] = useState(false);
    return (
      <>
        <Button onClick={() => setIsOpen(true)}>Open settings</Button>
        {isOpen && (
          <Dialog onOpenChange={() => setIsOpen(false)}>
            <p>Settings</p>
          </Dialog>
        )}
      </>
    );
  }

  it("does not dismiss from the opening tap's synthetic click", () => {
    render(<OpeningButton />);
    tap(screen.getByRole('button', { name: 'Open settings' }));
    const scrim = screen.getAllByRole('presentation')[0];
    fireEvent.click(scrim);

    expect(screen.getByText('Settings')).toBeInTheDocument();
  });

  it('dismisses when the touch began on the scrim', () => {
    render(<OpeningButton />);
    tap(screen.getByRole('button', { name: 'Open settings' }));
    const scrim = screen.getAllByRole('presentation')[0];
    fireEvent.pointerDown(scrim);
    fireEvent.click(scrim);

    expect(screen.queryByText('Settings')).toBeNull();
  });
});
