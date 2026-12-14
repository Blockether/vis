// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import type { GatewayClient } from '../lib/gateway';
import type { QueuedTurn } from '../lib/types';
import { QueuedTurnsTray } from './QueuedTurnsTray';

afterEach(cleanup);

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
  it('shows image references once, without a redundant filename badge', async () => {
    const preview = '[IMAGE #1] Inspect the screenshot';
    const fetchTurnAttachments = vi.fn().mockResolvedValue([
      { filename: 'manifest.png', media_type: 'image/png', base64: 'iVBORw0KGgo=' },
    ]);
    render(
      <QueuedTurnsTray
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
      <QueuedTurnsTray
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
      <QueuedTurnsTray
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

    const pencil = screen.getByRole('button', { name: 'Edit queued message 1' });
    fireEvent.click(pencil);
    expect(onEdit).toHaveBeenCalledWith(queued[0]);
    expect(pencil).toBeDisabled();
    await waitFor(() => expect(onError).toHaveBeenCalledWith('queue changed first'));
    expect(pencil).toBeEnabled();
    expect(screen.getByText('Inspect the release manifest')).toBeVisible();
  });

  // User report: the pencil was dimmer than the trash and Send beside it.
  it('gives the row actions one rest ink', () => {
    render(
      <QueuedTurnsTray
        client={gateway()}
        sid="session-1"
        queued={queued}
        paused={null}
        running
        onMove={() => {}}
        onEdit={noEdit}
        onError={() => {}}
      />,
    );

    for (const name of ['Remove queued message 1', 'Edit queued message 1', 'Send queued message 1 now']) {
      const action = screen.getByRole('button', { name });
      expect(action).toHaveClass('text-white');
      expect(action).not.toHaveClass('text-dialog-hint');
    }
  });

  it('renders nothing for a paused queue without messages', () => {
    const { container } = render(
      <QueuedTurnsTray client={gateway()} sid="session-1" queued={[]} running={false}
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
      <QueuedTurnsTray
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

    fireEvent.click(screen.getByRole('button', { name: 'Remove queued message 1' }));
    expect(client.deleteQueuedTurn).toHaveBeenCalledWith('session-1', 'turn-2');
    expect(screen.getByText('Inspect the release manifest')).toBeVisible();
    await waitFor(() => expect(onError).toHaveBeenCalledWith('queue changed first'));
  });
});

describe('send now', () => {
  it('marks one row through the gateway and keeps the row until the mirror arrives', async () => {
    const client = gateway();
    render(
      <QueuedTurnsTray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[queued[0], second]}
        paused={null}
        running
        onError={() => {}}
      />,
    );

    const arrow = screen.getByRole('button', { name: 'Send queued message 2 now' });
    // The label names the press, so the button is no aria-pressed toggle.
    expect(arrow).not.toHaveAttribute('aria-pressed');
    fireEvent.click(arrow);
    expect(client.markQueuedTurn).toHaveBeenCalledTimes(1);
    expect(client.markQueuedTurn).toHaveBeenCalledWith('session-1', 'turn-3', 'next_iteration');
    // Busy, not rewritten: the gateway's `turn.queued.updated` paints the mark.
    expect(screen.getByText('Summarize the failed checks')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Send queued message 1 now' })).toBeEnabled();
    expect(screen.queryByText('next iter')).not.toBeInTheDocument();
    await waitFor(() =>
      expect(screen.getByRole('button', { name: 'Send queued message 2 now' })).toBeEnabled(),
    );
  });

  it('shows a marked row and unmarks it on the second press', () => {
    const client = gateway();
    render(
      <QueuedTurnsTray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[queued[0], { ...second, deliver: 'next_iteration' }]}
        paused={null}
        running
        onError={() => {}}
      />,
    );

    expect(screen.getByText('next iter')).toBeVisible();
    // The number takes the message's size and line height, so both share one baseline.
    // User report: a marked row still said Send it now. Its button now names the undo.
    const unsend = screen.getByRole('button', { name: 'Unsend queued message 2' });
    fireEvent.click(unsend);
    expect(client.markQueuedTurn).toHaveBeenCalledWith('session-1', 'turn-3', 'turn_end');
  });

  it('marks the whole queue from the header and disables it once all rows are marked', async () => {
    const client = gateway({ sendQueueNow: vi.fn().mockRejectedValue(new Error('gateway away')) });
    const onError = vi.fn();
    const { rerender } = render(
      <QueuedTurnsTray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[queued[0], second]}
        paused={null}
        running
        onError={onError}
      />,
    );

    const all = screen.getByRole('button', { name: 'Send all queued messages now' });
    expect(all).toHaveTextContent(/^Send all now$/);
    fireEvent.click(all);
    expect(client.sendQueueNow).toHaveBeenCalledWith('session-1');
    await waitFor(() => expect(onError).toHaveBeenCalledWith('gateway away'));

    rerender(
      <QueuedTurnsTray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[
          { ...queued[0], deliver: 'next_iteration' },
          { ...second, deliver: 'next_iteration' },
        ]}
        paused={null}
        running
        onError={onError}
      />,
    );
    expect(screen.getByRole('button', { name: 'Send all queued messages now' })).toBeDisabled();
  });

  it('offers no controls without a running turn and none on command rows', () => {
    const client = gateway();
    const { rerender } = render(
      <QueuedTurnsTray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[queued[0], second]}
        paused={null}
        running={false}
        onError={() => {}}
      />,
    );

    expect(screen.queryByRole('button', { name: /now$/ })).not.toBeInTheDocument();

    rerender(
      <QueuedTurnsTray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[
          { ...second, turnId: 'cmd-1', request: '/compact', preview: '/compact' },
          { ...second, turnId: 'cmd-2', request: '!git status', preview: '!git status' },
        ]}
        paused={null}
        running
        onError={() => {}}
      />,
    );
    expect(screen.queryByRole('button', { name: /^Send/ })).not.toBeInTheDocument();
    expect(screen.getAllByRole('button', { name: /Remove queued message/ })).toHaveLength(2);

    rerender(
      <QueuedTurnsTray
        client={client}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[{ ...second, turnId: 'cmd-1', request: '/compact', preview: '/compact' }, second]}
        paused={null}
        running
        onError={() => {}}
      />,
    );
    expect(
      screen.queryByRole('button', { name: 'Send queued message 1 now' }),
    ).not.toBeInTheDocument();
    expect(screen.getByRole('button', { name: 'Send queued message 2 now' })).toBeEnabled();
    // One markable row: its own button is enough, the header offers no Send all.
    expect(
      screen.queryByRole('button', { name: 'Send all queued messages now' }),
    ).not.toBeInTheDocument();
  });

  // Regression, user report: one queued message showed "Send all now" next to its own
  // "Send it now". The header button starts at two markable rows.
  it('offers no header button for a single queued message', () => {
    render(
      <QueuedTurnsTray
        client={gateway()}
        sid="session-1"
        onMove={() => {}}
        onEdit={noEdit}
        queued={[queued[0]]}
        paused={null}
        running
        onError={() => {}}
      />,
    );

    expect(screen.getByRole('button', { name: 'Send queued message 1 now' })).toBeEnabled();
    expect(
      screen.queryByRole('button', { name: 'Send all queued messages now' }),
    ).not.toBeInTheDocument();
  });
});
