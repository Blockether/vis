// @vitest-environment jsdom
import { type ComponentProps, useState } from 'react';
import { cleanup, fireEvent, render as mount, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import type { GatewayClient } from '../lib/gateway';
import type { QueuedTurn } from '../lib/types';
import { QueuedTurnsTray } from './QueuedTurnsTray';

afterEach(cleanup);

/** The footer owns the fold. */
function Tray(props: Omit<ComponentProps<typeof QueuedTurnsTray>, 'open' | 'onOpenChange' | 'listId' | 'onSteer'> & Partial<Pick<ComponentProps<typeof QueuedTurnsTray>, 'onSteer'>>) {
  const [open, setOpen] = useState(false);
  return <QueuedTurnsTray onSteer={vi.fn()} {...props} open={open} onOpenChange={setOpen} listId="queue" />;
}

/** The tray starts folded, so a test of its rows opens it first. */
function render(tray: Parameters<typeof mount>[0]) {
  const view = mount(tray);
  const toggle = screen.queryByRole('button', { name: 'Queued', expanded: false });
  if (toggle) fireEvent.click(toggle);
  return view;
}

const queued: QueuedTurn[] = [
  {
    turnId: 'turn-2',
    request: 'Inspect the release manifest',
    preview: 'Inspect the release manifest',
    attachments: [{ filename: 'manifest.png', mediaType: 'image/png', sizeLabel: '24 KB' }],
  },
];

function gateway(methods: Partial<GatewayClient> = {}): GatewayClient {
  return {
    editQueuedTurn: vi.fn().mockResolvedValue(undefined),
    markQueuedTurn: vi.fn().mockResolvedValue(undefined),
    sendQueueNow: vi.fn().mockResolvedValue(undefined),
    deleteQueuedTurn: vi.fn().mockResolvedValue(undefined),
    resumeQueue: vi.fn().mockResolvedValue(undefined),
    ...methods,
  } as unknown as GatewayClient;
}

const noEdit = () => Promise.resolve();

const second: QueuedTurn = {
  turnId: 'turn-3',
  request: 'Summarize the failed checks',
  preview: 'Summarize the failed checks',
  attachments: [],
};

describe('queued turns tray', () => {
  // User report: a message added to the queue opened the folded tray.
  it('stays folded when messages join the queue, until the person opens it', () => {
    const tray = (rows: QueuedTurn[]) => <Tray client={gateway()} sid="s" queued={rows}
      running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />;
    const view = mount(tray([]));
    view.rerender(tray([queued[0]]));
    expect(screen.getByRole('button', { name: 'Queued', expanded: false })).toBeVisible();
    view.rerender(tray([queued[0], second]));
    expect(screen.queryByRole('region', { name: 'Queued messages' })).toBeNull();
  });

  // User request: "Vis is working", "Queued" and "Team" share one font.
  it('types its label like the phase line', () => {
    render(<Tray client={gateway()} sid="s" queued={queued}
      running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />);
    expect(screen.getByText('Queued')).toHaveClass('face-app', 'type-turn-meta', 'emphasis-regular', 'slant-aside');
  });

  it('folds the queue under a header without a visible count and keeps its rows in order', () => {
    render(<Tray client={gateway()} sid="s" queued={[queued[0], second]}
      running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />);
    expect(screen.getByRole('region', { name: 'Queued messages' })).toHaveClass('select-none');
    const toggle = screen.getByRole('button', { name: 'Queued', expanded: true });
    expect(toggle).toHaveTextContent(/^Queued$/);
    fireEvent.click(toggle);
    expect(screen.queryByRole('region', { name: 'Queued messages' })).toBeNull();
    fireEvent.click(toggle);
    expect(screen.getAllByRole('button', { name: /Edit queued message/ }).map(row => row.textContent)).toEqual([queued[0].preview, second.preview]);
  });

  // User decision: the running line has the toggle, so the folded queue adds no row.
  it('draws only its open list when the running line holds the toggle', () => {
    const tray = (open: boolean, rows: QueuedTurn[]) => <QueuedTurnsTray client={gateway()} sid="s" queued={rows}
      open={open} onOpenChange={vi.fn()} onSteer={vi.fn()} listId="queue" inPhaseLine
      running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />;
    const view = mount(tray(false, queued));
    expect(screen.queryByRole('region', { name: 'Queued messages' })).toBeNull();
    expect(view.container.firstElementChild).toHaveClass('h-0');
    expect(view.container.firstElementChild).toHaveAttribute('inert');
    view.rerender(tray(true, queued));
    expect(screen.getByRole('region', { name: 'Queued messages' })).toBeVisible();
    expect(screen.queryByText('Queued')).toBeNull();
    view.rerender(tray(true, [queued[0], second]));
    // User decision: a row shows the message only, with no number.
    expect(screen.getAllByRole('listitem').map(item => item.textContent)).not.toContainEqual(expect.stringMatching(/^\d/));
  });

  // User request: the list slides open and the composer under it stays still. A motion cut at the
  // space under the list would jump at its end.
  it('slides the list over its whole height, not only the space above the window edge', () => {
    const animate = vi.fn(() => Object.assign(new EventTarget(), { cancel: vi.fn() }));
    Object.defineProperty(HTMLElement.prototype, 'animate', { configurable: true, value: animate });
    const rect = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect')
      .mockReturnValue(new DOMRect(0, window.innerHeight - 100, 320, 200));
    try {
      const tray = (open: boolean) => <QueuedTurnsTray client={gateway()} sid="s" queued={queued}
        open={open} onOpenChange={vi.fn()} onSteer={vi.fn()} listId="queue" inPhaseLine
        running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />;
      const view = mount(tray(false));
      view.rerender(tray(true));
      expect(animate).toHaveBeenLastCalledWith([{ blockSize: '0px' }, { blockSize: '200px' }], expect.anything());
      view.rerender(tray(false));
      expect(animate).toHaveBeenLastCalledWith([{ blockSize: '200px' }, { blockSize: '0px' }], expect.anything());
    } finally {
      rect.mockRestore();
      Reflect.deleteProperty(HTMLElement.prototype, 'animate');
    }
  });

  // User decision: the whole row drags, so it needs no grip. The arrow keys stay.
  it('shows no grip and reorders with the arrow keys', () => {
    const onMove = vi.fn();
    render(<Tray client={gateway()} sid="s" queued={[queued[0], second]}
      running={false} paused={null} onMove={onMove} onEdit={noEdit} onError={vi.fn()} />);
    expect(screen.queryByRole('button', { name: /Reorder/ })).toBeNull();
    const text = screen.getByRole('button', { name: 'Edit queued message 1' });
    fireEvent.keyDown(text, { key: 'ArrowUp' });
    expect(onMove).not.toHaveBeenCalled();
    fireEvent.keyDown(text, { key: 'ArrowDown' });
    expect(onMove).toHaveBeenCalledExactlyOnceWith(queued[0], 2);
  });

  it('keeps the focus on the message that an arrow key moved', () => {
    const tray = (rows: QueuedTurn[], moving: boolean) => (
      <Tray client={gateway()} sid="s" queued={rows} moving={moving}
        running={false} paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />
    );
    const { rerender } = render(tray([queued[0], second], false));
    const text = screen.getByRole('button', { name: 'Edit queued message 1' });
    text.focus();
    fireEvent.keyDown(text, { key: 'ArrowDown' });
    rerender(tray([second, queued[0]], true));
    // A browser drops the focus of a disabled control. jsdom keeps it.
    text.blur();
    rerender(tray([second, queued[0]], false));
    expect(screen.getByRole('button', { name: 'Edit queued message 2' })).toHaveFocus();
  });

  it.each(['pointerCancel', 'pointerUp'] as const)('commits a drag only on release: %s', end => {
    const onMove = vi.fn();
    render(<Tray client={gateway()} sid="s" queued={[queued[0], second]}
      running={false} paused={null} onMove={onMove} onEdit={noEdit} onError={vi.fn()} />);
    expect(screen.getByRole('button', { name: 'Queued' }).querySelector('svg')).toHaveClass('lucide-list-plus');
    const rows = screen.getAllByRole('listitem');
    rows.forEach((row, i) => {
      vi.spyOn(row, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, i * 36, 320, 36));
    });
    const pointer = { pointerType: 'mouse', pointerId: 7, button: 0, clientY: 16 };
    fireEvent.pointerDown(rows[0], pointer);
    fireEvent.pointerMove(rows[0], { ...pointer, clientY: 56 });
    expect(onMove).not.toHaveBeenCalled();
    fireEvent[end](rows[0], { ...pointer, clientY: 56 });
    expect(onMove).toHaveBeenCalledTimes(end === 'pointerUp' ? 1 : 0);
  });

  describe('dragging a row by its text', () => {
    const setup = () => {
      const onMove = vi.fn();
      const onEdit = vi.fn(noEdit);
      render(<Tray client={gateway()} sid="s" queued={[queued[0], second]}
        running={false} paused={null} onMove={onMove} onEdit={onEdit} onError={vi.fn()} />);
      const rows = screen.getAllByRole('listitem');
      rows.forEach((row, i) => {
        vi.spyOn(row, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, i * 36, 320, 36));
      });
      return { onMove, onEdit, rows, text: screen.getByRole('button', { name: 'Edit queued message 1' }) };
    };
    const press = { pointerId: 7, button: 0, clientX: 80, clientY: 16 };
    afterEach(() => { vi.useRealTimers(); });

    // User report: only the grip could move a message.
    it('moves the message with a mouse and does not open the editor', () => {
      const { onMove, onEdit, rows, text } = setup();
      const pointer = { ...press, pointerType: 'mouse' };
      fireEvent.pointerDown(text, pointer);
      fireEvent.pointerMove(text, { ...pointer, clientY: 56 });
      fireEvent.pointerUp(rows[0], { ...pointer, clientY: 56 });
      fireEvent.click(text, { detail: 1 });
      expect(onMove).toHaveBeenCalledExactlyOnceWith(queued[0], 2);
      expect(onEdit).not.toHaveBeenCalled();
    });

    // User report: a dragged row left the list, and nothing showed where it would land.
    it('keeps the rows in place and marks the gap that takes the message', async () => {
      const { onMove, rows, text } = setup();
      const pointer = { ...press, pointerType: 'mouse' };
      const dragTo = async (clientY: number) => {
        fireEvent.pointerMove(text, { ...pointer, clientY });
        // The line follows the pointer once per frame.
        await new Promise(resolve => requestAnimationFrame(resolve));
      };
      fireEvent.pointerDown(text, pointer);
      await dragTo(4000);
      expect(rows[1]).toHaveAttribute('data-drop', 'after');
      rows.forEach(row => expect(row.style.translate).toBe(''));
      // The gaps beside the row keep its place, so they show no line.
      await dragTo(30);
      rows.forEach(row => expect(row).not.toHaveAttribute('data-drop'));
      await dragTo(4000);
      fireEvent.keyDown(window, { key: 'Escape' });
      rows.forEach(row => expect(row).not.toHaveAttribute('data-drop'));
      fireEvent.pointerUp(rows[0], { ...pointer, clientY: 4000 });
      expect(onMove).not.toHaveBeenCalled();
    });

    it('keeps a plain click for the editor', () => {
      const { onMove, onEdit, text } = setup();
      const pointer = { ...press, pointerType: 'mouse' };
      fireEvent.pointerDown(text, pointer);
      fireEvent.pointerUp(text, pointer);
      fireEvent.click(text, { detail: 1 });
      expect(onEdit).toHaveBeenCalledOnce();
      expect(onMove).not.toHaveBeenCalled();
    });

    it('lifts the message after a held touch and leaves a quick swipe to the scroller', () => {
      vi.useFakeTimers();
      const { onMove, rows, text } = setup();
      const pointer = { ...press, pointerType: 'touch' };
      fireEvent.pointerDown(text, pointer);
      fireEvent.pointerMove(text, { ...pointer, clientY: 56 });
      vi.advanceTimersByTime(1000);
      expect(rows[0]).not.toHaveAttribute('data-dragging');
      expect(fireEvent.touchMove(text)).toBe(true);
      fireEvent.pointerUp(text, { ...pointer, clientY: 56 });
      expect(onMove).not.toHaveBeenCalled();

      fireEvent.pointerDown(text, pointer);
      vi.advanceTimersByTime(400);
      expect(rows[0]).toHaveAttribute('data-dragging');
      // The page must not scroll under a lifted row.
      expect(fireEvent.touchMove(text)).toBe(false);
      fireEvent.pointerMove(text, { ...pointer, clientY: 56 });
      fireEvent.pointerUp(rows[0], { ...pointer, clientY: 56 });
      expect(onMove).toHaveBeenCalledExactlyOnceWith(queued[0], 2);
    });

    it('does not drag from the row actions', () => {
      const { onMove } = setup();
      const pointer = { ...press, pointerType: 'mouse' };
      const action = screen.getByRole('button', { name: 'Delete queued message 1' });
      fireEvent.pointerDown(action, pointer);
      fireEvent.pointerMove(action, { ...pointer, clientY: 56 });
      fireEvent.pointerUp(action, { ...pointer, clientY: 56 });
      expect(onMove).not.toHaveBeenCalled();
    });
  });

  // User report: a paste opened from the queue was as narrow as its chip, a word per line.
  // User request: a queued row shows the words of a message without Markdown marks or styles.
  it('shows a Markdown message as plain words', () => {
    const text = '# Plan\nCheck **the build** and `npm test`\n- one';
    render(<Tray client={gateway()} sid="s" queued={[{ ...second, request: text, preview: text }]}
      running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />);
    const tray = screen.getByRole('region', { name: 'Queued messages' });
    expect(tray.textContent?.replace(/\s+/g, ' ')).toContain('Plan Check the build and npm test • one');
    expect(tray.querySelector('strong, code, h1, li ul')).toBeNull();
  });

  it('opens a paste panel as wide as the queue, not the chip', () => {
    const preview = ['````vis-paste', '[Pasted #2: 1 line, 40B]', 'Zeby szukac dalej, potrzebuje dwoch rzeczy', '````', ' ddd'].join('\n');
    const rect = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      const width = this.hasAttribute('data-chip-frame') ? 600 : 80;
      return { left: 10, top: 10, right: 10 + width, bottom: 30, width, height: 20, x: 10, y: 10, toJSON: () => ({}) } as DOMRect;
    });
    try {
      render(
        <Tray client={gateway()} sid="session-1" queued={[{ ...second, request: preview, preview }]}
          paused={null} running={false} onMove={() => {}} onEdit={noEdit} onError={() => {}} />,
      );
      fireEvent.click(screen.getByRole('button', { name: /Pasted #2/ }));
      const panel = document.body.querySelector('[data-slot="popover-content"]') as HTMLElement;
      expect(panel.style.getPropertyValue('--menu-width')).toBe('600px');
    } finally {
      rect.mockRestore();
    }
  });

  it('shows image references once, without a redundant filename badge', async () => {
    const preview = '[IMAGE #1] Inspect the screenshot';
    const fetchTurnAttachments = vi.fn().mockResolvedValue([
      { filename: 'manifest.png', media_type: 'image/png', base64: 'iVBORw0KGgo=' },
    ]);
    render(
      <Tray
        client={gateway({ fetchTurnAttachments })}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[{ ...queued[0], request: preview, preview }]}
        paused={null}
        running={false}
        onError={() => {}}
      />,
    );

    const chip = screen.getByRole('button', { name: 'Image #1' });
    expect(chip).toBeVisible();
    expect(screen.queryByText(/\[IMAGE #1\]/)).not.toBeInTheDocument();
    expect(screen.getByText('Inspect the screenshot')).toBeVisible();
    expect(screen.queryByText('manifest.png')).not.toBeInTheDocument();
    await waitFor(() => expect(fetchTurnAttachments).toHaveBeenCalledWith('session-1', 'turn-2', expect.any(AbortSignal)));
    fireEvent.click(chip);
    expect(await screen.findByRole('img', { name: 'manifest.png' })).toBeVisible();
  });

  it('keeps attachment-only and empty messages identifiable', () => {
    render(
      <Tray
        client={gateway()}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[
          { ...queued[0], request: '', preview: '' },
          { turnId: 'empty', request: '', preview: '', attachments: [] },
        ]}
        paused={null}
        running={false}
        onError={() => {}}
      />,
    );

    expect(screen.getByText('manifest.png')).toBeInTheDocument();
    expect(screen.getByText('(empty)')).toBeInTheDocument();
  });

  it('keeps the row when opening the editor fails', async () => {
    const onEdit = vi.fn().mockRejectedValue(new Error('queue changed first'));
    const onError = vi.fn();
    render(
      <Tray
        client={gateway()}
        sid="session-1"
        queued={queued}
        paused={null}
        running={false}
        onMove={() => {}}
        onEdit={onEdit}
        onError={onError}
      />,
    );

    const message = screen.getByRole('button', { name: 'Edit queued message 1' });
    fireEvent.click(screen.getByText(queued[0].preview));
    expect(onEdit).toHaveBeenCalledWith(queued[0]);
    expect(message).toBeDisabled();
    expect(await screen.findByText('queue changed first')).toBeVisible();
    expect(message).toBeEnabled();
    expect(screen.getByText('Inspect the release manifest')).toBeVisible();
  });

  // User report: the X read as close, not delete.
  it('shows a bin on the delete action', () => {
    render(<Tray client={gateway()} sid="s" queued={queued}
      running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />);
    const action = screen.getByRole('button', { name: 'Delete queued message 1' });
    expect(action).toHaveAttribute('title', 'Delete queued message');
    expect(action.querySelector('svg')).toHaveClass('lucide-trash-2');
  });

  it('renders nothing for a paused queue without messages', () => {
    const { container } = render(
      <Tray client={gateway()} sid="session-1" queued={[]} running={false}
        paused={{ held: 0, reason: 'turn_failed' }} onMove={() => {}} onEdit={noEdit} onError={() => {}} />,
    );
    expect(container).toBeEmptyDOMElement();
  });

  it('owns removal and paused-queue recovery, including failures', async () => {
    const failure = new Error('queue changed first');
    const client = gateway({
      deleteQueuedTurn: vi.fn().mockRejectedValue(failure),
    });
    const onError = vi.fn();
    render(
      <Tray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={queued}
        paused={{ held: 2, reason: 'turn_failed' }}
        running={false}
        onError={onError}
      />,
    );

    expect(screen.queryByText(/Queue paused|Continue queue/)).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Continue queue' }));
    expect(client.resumeQueue).toHaveBeenCalledWith('session-1');

    fireEvent.click(screen.getByRole('button', { name: 'Delete queued message 1' }));
    expect(client.deleteQueuedTurn).toHaveBeenCalledWith('session-1', 'turn-2');
    expect(screen.getByText('Inspect the release manifest')).toBeVisible();
    await waitFor(() => expect(onError).toHaveBeenCalledWith('queue changed first'));
  });
});

// User decision: one line to pull in place of an arrow on each message.
describe('the steer line', () => {
  const third: QueuedTurn = { ...second, turnId: 'turn-4', request: 'Update the docs', preview: 'Update the docs' };
  const setup = (rows: QueuedTurn[], running = true) => {
    const onMove = vi.fn();
    const onSteer = vi.fn();
    render(<Tray client={gateway()} sid="s" queued={rows} running={running} paused={null}
      onMove={onMove} onSteer={onSteer} onEdit={noEdit} onError={vi.fn()} />);
    const items = screen.getAllByRole('listitem');
    items.forEach((item, i) => vi.spyOn(item, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, i * 30, 320, 30)));
    // The list is taller than any drag here, so no drag scrolls it.
    vi.spyOn(screen.getByRole('region', { name: 'Queued messages' }), 'getBoundingClientRect').mockReturnValue(new DOMRect(0, -500, 320, 1000));
    const drag = (from: number, clientY: number, pointerType = 'mouse') => {
      const pointer = { pointerType, pointerId: 7, button: 0, clientX: 40 };
      fireEvent.pointerDown(items[from], { ...pointer, clientY: from * 30 + 15 });
      fireEvent.pointerMove(items[from], { ...pointer, clientY });
      fireEvent.pointerUp(items[from], { ...pointer, clientY });
    };
    return { onMove, onSteer, items, drag };
  };
  const marked = (row: QueuedTurn): QueuedTurn => ({ ...row, deliver: 'next_iteration' });

  // User report: the messages were smaller than the Team and Queued labels.
  it('sets the message at the size of the footer labels', () => {
    render(<Tray client={gateway()} sid="s" queued={queued}
      running paused={null} onMove={vi.fn()} onEdit={noEdit} onError={vi.fn()} />);
    expect(screen.getByRole('button', { name: 'Edit queued message 1' }).parentElement).toHaveClass('type-trace-copy');
  });

  it.each(['mouse', 'touch'])('steers the messages above it in one call: %s', (pointerType) => {
    const { onSteer, onMove, items, drag } = setup([queued[0], second, third]);
    expect(items[0]).toHaveTextContent('Pull down to steer');
    expect(screen.queryByRole('button', { name: /steer/i })).toBeNull();
    drag(0, 80, pointerType);
    expect(onSteer).toHaveBeenCalledExactlyOnceWith(['turn-2', 'turn-3']);
    expect(onMove).not.toHaveBeenCalled();
    items.forEach(item => expect(item.style.translate).toBe(''));
  });

  it('follows the pointer while it is pulled', async () => {
    const { items } = setup([queued[0], second]);
    const pointer = { pointerType: 'mouse', pointerId: 7, button: 0, clientX: 40 };
    fireEvent.pointerDown(items[0], { ...pointer, clientY: 15 });
    fireEvent.pointerMove(items[0], { ...pointer, clientY: 50 });
    await new Promise(resolve => requestAnimationFrame(resolve));
    expect(items.map(item => item.style.translate)).toEqual(['0px 30px', '0px -30px', '']);
    fireEvent.keyDown(window, { key: 'Escape' });
    expect(items.map(item => item.style.translate)).toEqual(['', '', '']);
  });

  // The screen stops the running turn on an Escape that nothing took.
  it('takes Escape for the drag only while an entry is lifted', () => {
    const { items } = setup([queued[0], second]);
    const pointer = { pointerType: 'mouse', pointerId: 7, button: 0, clientX: 40 };
    fireEvent.pointerDown(items[1], { ...pointer, clientY: 45 });
    fireEvent.pointerMove(items[1], { ...pointer, clientY: 80 });
    expect(fireEvent.keyDown(document.body, { key: 'Escape' })).toBe(false);
    expect(fireEvent.keyDown(document.body, { key: 'Escape' })).toBe(true);
  });

  it('moves with the arrow keys', () => {
    const { onSteer } = setup([marked(queued[0]), second]);
    const line = screen.getByRole('slider');
    expect(line).toHaveAttribute('aria-valuenow', '1');
    fireEvent.keyDown(line, { key: 'ArrowDown' });
    fireEvent.keyDown(line, { key: 'ArrowUp' });
    expect(onSteer.mock.calls).toEqual([[['turn-2', 'turn-3']], [[]]]);
  });

  it('puts the steered messages first, also when they stand later in the shared queue', () => {
    const { items } = setup([queued[0], second, marked(third)]);
    expect(items.map(item => item.textContent)).toEqual([third.preview, 'Steer above, after the turn below', queued[0].preview, second.preview]);
  });

  it('changes the order below the line without steering', () => {
    const { onMove, onSteer, drag } = setup([queued[0], second, third]);
    drag(3, 35);
    expect(onMove).toHaveBeenCalledExactlyOnceWith(third, 1);
    expect(onSteer).not.toHaveBeenCalled();
  });

  it('steers a message dragged over the line, and takes it back', () => {
    const first = setup([marked(queued[0]), second, third]);
    first.drag(3, 2);
    expect(first.onMove).toHaveBeenCalledExactlyOnceWith(third, 1, 'next_iteration');
    cleanup();
    const back = setup([marked(queued[0]), marked(second), third]);
    back.drag(0, 118);
    expect(back.onMove).toHaveBeenCalledExactlyOnceWith(marked(queued[0]), 3, 'turn_end');
  });

  // User report: a message dragged to the gap beside the line showed no mark there.
  it('marks the gap beside the line for a dragged message', async () => {
    const { items } = setup([marked(queued[0]), second, third]);
    const pointer = { pointerType: 'mouse', pointerId: 7, button: 0, clientX: 40 };
    const dragTo = async (clientY: number) => {
      fireEvent.pointerMove(items[3], { ...pointer, clientY });
      await new Promise(resolve => requestAnimationFrame(resolve));
    };
    fireEvent.pointerDown(items[3], { ...pointer, clientY: 105 });
    await dragTo(35);
    expect(items[1]).toContainElement(screen.getByRole('slider'));
    expect(items[1]).toHaveAttribute('data-drop', 'before');
    expect(items[1]).toHaveClass('data-drop:after:bg-drop-line');
    await dragTo(50);
    expect(items[2]).toHaveAttribute('data-drop', 'before');
    expect(items[2]).toHaveClass('data-drop:after:bg-drop-line');
    fireEvent.keyDown(window, { key: 'Escape' });
  });

  // User report: one message has nothing to divide, so a line there made no sense.
  it('gives a single message the word Steer in place of the line', () => {
    const { onSteer, items } = setup([queued[0]]);
    expect(items).toHaveLength(1);
    expect(screen.queryByRole('slider')).toBeNull();
    const steer = screen.getByRole('button', { name: 'Steer, queued message 1' });
    expect(steer).toHaveTextContent(/^Steer$/);
    fireEvent.click(steer);
    expect(onSteer).toHaveBeenLastCalledWith(['turn-2']);
    cleanup();
    const back = setup([marked(queued[0])]);
    fireEvent.click(screen.getByRole('button', { name: 'Next step, queued message 1' }));
    expect(back.onSteer).toHaveBeenLastCalledWith([]);
    cleanup();
    setup([queued[0], second]);
    expect(screen.queryByRole('button', { name: /^Steer/ })).toBeNull();
    cleanup();
    setup([queued[0]], false);
    expect(screen.queryByRole('button', { name: /^Steer/ })).toBeNull();
  });

  it('keeps commands under the line and needs a running turn', () => {
    const command = { ...second, turnId: 'cmd', request: '/compact', preview: '/compact' };
    const { onMove, onSteer, drag } = setup([command, third]);
    drag(0, 85);
    expect(onSteer).toHaveBeenCalledExactlyOnceWith(['turn-4']);
    drag(1, 2);
    expect(onMove).not.toHaveBeenCalled();
    cleanup();
    setup([command]);
    expect(screen.queryByRole('slider')).toBeNull();
    cleanup();
    setup([queued[0], second], false);
    expect(screen.queryByRole('slider')).toBeNull();
  });
});
