// @vitest-environment jsdom
import { fireEvent, render } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';

import { STORY_GATEWAYS, STORY_SESSION_ROW } from '@/test-data/gateway-data';
import { EMPTY_DRAFT_MESSAGE } from '@/lib/draft-messages';
import { SessionRow, type SessionRowCommands } from '@/components/SessionRow/SessionRow';

// Regression, this Vis session (paraphrased: "switching between sessions on the web is
// very slow"): the read began only after the click had mounted the screen.
describe('pressing a session row', () => {
  const row = (isOpen = false) => {
    const end = vi.fn();
    const commands: SessionRowCommands = {
      open: vi.fn(),
      rename: vi.fn(async () => {}),
      requestDelete: vi.fn(),
      toggleStar: vi.fn(),
      press: vi.fn(() => end),
    };
    const view = render(
      <SessionRow
        session={STORY_SESSION_ROW}
        space={null}
        draft={EMPTY_DRAFT_MESSAGE}
        conn={STORY_GATEWAYS[0]}
        needle=""
        commands={commands}
        deletion={null}
        isOpen={isOpen}
      />,
    );
    const surface = view.container.querySelector<HTMLElement>('[data-row-surface]');
    if (!surface) throw new Error('The row has no pressable surface.');
    return { commands, surface, end };
  };

  it('starts the read before the click lands', () => {
    const { commands, surface, end } = row();
    fireEvent.pointerEnter(surface, { pointerType: 'mouse' });
    expect(commands.press).not.toHaveBeenCalled();
    fireEvent.pointerDown(surface, { button: 0, pointerType: 'touch' });
    expect(commands.press).toHaveBeenCalledExactlyOnceWith(STORY_GATEWAYS[0], STORY_SESSION_ROW);
    fireEvent.pointerUp(window);
    expect(end).not.toHaveBeenCalled();
  });

  it.each(['pointercancel', 'dragend'])('ends the read when the press opens nothing: %s', (type) => {
    const { surface, end } = row();
    fireEvent.pointerDown(surface, { button: 0, pointerType: 'touch' });
    fireEvent(window, new Event(type));
    expect(end).toHaveBeenCalledOnce();
  });

  it('reads nothing for a selection or for the session beside the list', () => {
    const { commands, surface } = row();
    fireEvent.pointerDown(surface, { button: 0, pointerType: 'mouse', shiftKey: true });
    expect(commands.press).not.toHaveBeenCalled();
    const open = row(true);
    fireEvent.pointerDown(open.surface, { button: 0, pointerType: 'mouse' });
    expect(open.commands.press).not.toHaveBeenCalled();
  });
});
