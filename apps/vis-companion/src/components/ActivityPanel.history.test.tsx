// @vitest-environment jsdom
// #212: complete durable history stays reachable; the band reads it whole, never in pages.
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { ActivityHistoryContext, ActivityPanel } from './ActivityPanel';
import { activityProjectionFromWire } from '../lib/activity';
import {
  activityHistoryPage as page,
  groupedActivityHistoryPage as groupPage,
  GROUPED_ACTIVITY_HISTORY_IDS as ids,
} from '../dev/activity-history';

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

it('renders gateway fallback text and reads an old row by its operation name', () => {
  const activity = groupPage(ids[0]);
  activity.rows[0].fallback = { headline: 'Read by the gateway', object: 'canonical.clj' };
  const projection = activityProjectionFromWire(activity)!;
  render(<ActivityPanel activity={projection} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(screen.getByRole('button', { name: /Read ×2/ }));
  expect(screen.getByText('Read by the gateway')).toBeVisible();
  expect(screen.getByText('canonical.clj')).toBeVisible();
  expect(screen.getByText('cat')).toBeVisible();
});

it('copies all retained operations while collapsed, then opens the whole history', async () => {
  const writeText = vi.fn().mockResolvedValue(undefined);
  vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
  const load = vi.fn(async (_id: string, after: number) => page(after));
  const text = 'ACTIVITY\n\nCanonical gateway text';
  const exportText = vi.fn().mockResolvedValue(text);
  render(
    <ActivityHistoryContext.Provider value={{ load, exportText }}>
      <ActivityPanel activity={page()} />
    </ActivityHistoryContext.Provider>,
  );
  const copy = screen.getByRole('button', { name: 'Copy activity' });
  expect(copy.closest('[data-disclosure-toggle]')).toBeNull();
  expect(load).not.toHaveBeenCalled();
  fireEvent.click(copy);
  await screen.findByRole('button', { name: 'Copied' });
  expect(writeText).toHaveBeenCalledTimes(1);
  expect(writeText).toHaveBeenCalledWith(text);
  expect(exportText).toHaveBeenCalledExactlyOnceWith(page().history!.id, 1, expect.any(AbortSignal));
  expect(load).not.toHaveBeenCalled();
  expect(screen.getByRole('button', { name: 'Expand Activity' })).toHaveAttribute(
    'aria-expanded',
    'false',
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(await screen.findByText('Operation 160')).toBeVisible();
  expect(screen.getByText('Operation 1')).toBeVisible();
});

it.each(['available', 'unavailable'])(
  'copies a loaded history when the gateway export is %s',
  async (availability) => {
    const writeText = vi.fn().mockResolvedValue(undefined);
    vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
    const load = vi.fn(async (_id: string, after: number) => page(after));
    const text = 'ACTIVITY\n\nCanonical gateway text';
    const exportText = vi.fn().mockResolvedValue(text);
    if (availability === 'unavailable') exportText.mockRejectedValue(new Error('Offline'));
    render(
      <ActivityHistoryContext.Provider value={{ load, exportText }}>
        <ActivityPanel activity={page()} />
      </ActivityHistoryContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    expect(await screen.findByText('Operation 160')).toBeVisible();
    const reads = load.mock.calls.length;
    fireEvent.click(screen.getByRole('button', { name: 'Copy activity' }));
    await screen.findByRole('button', { name: 'Copied' });
    expect(exportText).toHaveBeenCalledExactlyOnceWith(page().history!.id, 1, expect.any(AbortSignal));
    expect(writeText).toHaveBeenCalledTimes(1);
    if (availability === 'available') {
      expect(writeText).toHaveBeenCalledWith(text);
    } else {
      expect(writeText.mock.calls[0][0]).toContain('Operation 1');
      expect(writeText.mock.calls[0][0]).toContain('Operation 160');
    }
    expect(load).toHaveBeenCalledTimes(reads);
  },
);

it('replaces a cached running headline with the latest gateway headline', async () => {
  const running = groupPage(ids[2]);
  running.state = 'running';
  running.counts = { running: 1, succeeded: 1, failed: 0, cancelled: 0 };
  running.rows[0].state = 'running';
  running.rows[0].fallback = { headline: 'Reading', object: 'canonical.clj' };
  const load = vi.fn(async (_id: string, after: number) => groupPage(ids[2], after));
  const source = { load };
  const paint = (activity: typeof running) => (
    <ActivityHistoryContext.Provider value={source}>
      <ActivityPanel activity={activity} />
    </ActivityHistoryContext.Provider>
  );
  const view = render(paint(running));
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(await screen.findByRole('button', { name: /Read ×3/ }));
  expect(await screen.findByText('review-3-3.clj')).toBeVisible();
  expect(screen.getByText('Reading')).toBeVisible();
  load.mockImplementation(() => new Promise(() => {}));
  const failed = structuredClone(running);
  failed.state = 'failed';
  failed.counts = { running: 0, succeeded: 1, failed: 1, cancelled: 0 };
  failed.history!.revision++;
  failed.rows[0].state = 'failed';
  failed.rows[0].fallback = { headline: 'Read failed', object: 'canonical.clj' };
  view.rerender(paint(failed));
  expect(screen.getByText('Read failed')).toBeVisible();
  expect(screen.queryByText('Reading')).toBeNull();
});

it('keeps a newer loaded terminal row when an older receipt embeds the same row', async () => {
  const older = groupPage(ids[2], 2);
  older.state = 'running';
  older.counts = { running: 1, succeeded: 2, failed: 0, cancelled: 0 };
  older.rows[0].state = 'running';
  older.rows[0].fallback = { headline: 'Still reading' };
  const load = vi.fn(async (_id: string, after: number) => {
    const newer = groupPage(ids[2], after);
    newer.history!.revision = 2;
    if (after === 2) newer.rows[0].fallback = { headline: 'Read complete' };
    return newer;
  });
  const source = { load };
  const paint = (activity: typeof older) => (
    <ActivityHistoryContext.Provider value={source}>
      <ActivityPanel activity={activity} />
    </ActivityHistoryContext.Provider>
  );
  const view = render(paint(older));
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(await screen.findByRole('button', { name: /Read ×3/ }));
  expect(screen.getByText('Read complete')).toBeVisible();
  expect(screen.queryByText('Still reading')).toBeNull();
  expect(document.querySelectorAll('[data-activity-row="0:op-3"]')).toHaveLength(1);

  const completeButOlder = {
    ...older,
    history: { ...older.history!, after: 0 },
    rows: [...groupPage(ids[2]).rows, ...older.rows],
  };
  view.rerender(paint(completeButOlder));
  expect(screen.getByText('Read complete')).toBeVisible();
  expect(screen.queryByText('Still reading')).toBeNull();
});

it('keeps each invocation once when a new live page splits a cached group', async () => {
  const first = groupPage(ids[2]);
  const [read, other] = first.rows;
  const cached = {
    ...first,
    rows: [{ ...read, id: 'group', operation: 'inspect', children: [read, other] }],
  };
  const load = vi.fn(async (_id: string, after: number) => groupPage(ids[2], after));
  const source = { load };
  const paint = (activity: typeof first) => (
    <ActivityHistoryContext.Provider value={source}>
      <ActivityPanel activity={activity} />
    </ActivityHistoryContext.Provider>
  );
  const view = render(paint(cached));
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  await waitFor(() => expect(document.querySelector('[data-activity-row="0:op-3"]')).not.toBeNull());
  const group = '[data-activity-row="0:group"]';
  const toggle = document.querySelector<HTMLElement>(`${group} [data-disclosure-toggle]`)!;
  fireEvent.click(toggle);
  expect(document.querySelector(`${group} [data-activity-row="0:op-1"]`)).not.toBeNull();
  load.mockImplementation(() => new Promise(() => {}));
  const latest = structuredClone(first);
  latest.history!.revision++;
  latest.history!.next_after = read.sequence;
  latest.rows = [{ ...read, fallback: { headline: 'Newest read' } }];
  view.rerender(paint(latest));
  expect(document.querySelector(`${group} [data-activity-row="0:op-1"]`)).toBeNull();
  expect(document.querySelector(`${group} [data-activity-row="0:op-2"]`)).not.toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /Read ×2/ }));
  expect(screen.getByText('Newest read')).toBeVisible();
  expect(document.querySelectorAll('[data-activity-row="0:op-1"]')).toHaveLength(1);
  expect(document.querySelector('[data-activity-row="0:op-3"]')).not.toBeNull();
});

it('keeps offline Copy available and explains how to retry incomplete history', async () => {
  const writeText = vi.fn().mockResolvedValue(undefined);
  vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
  render(<ActivityPanel activity={page()} />);
  fireEvent.click(screen.getByRole('button', { name: 'Copy activity' }));
  const error = await screen.findByRole('alert');
  expect(error).toBeVisible();
  expect(error).toHaveTextContent('Reconnect');
  expect(screen.getByRole('button', { name: 'Copy failed. Try again.' })).toBeEnabled();
  expect(writeText).not.toHaveBeenCalled();
});

it('cancels a pending copy when a new history revision arrives', async () => {
  let finish!: (text: string) => void;
  const load = vi.fn();
  const exportText = vi.fn(
    (_id: string, _revision: number, _signal: AbortSignal) =>
      new Promise<string>((resolve) => {
        finish = resolve;
      }),
  );
  const writeText = vi.fn().mockResolvedValue(undefined);
  vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
  const paint = (activity: ReturnType<typeof page>) => (
    <ActivityHistoryContext.Provider value={{ load, exportText }}>
      <ActivityPanel activity={activity} />
    </ActivityHistoryContext.Provider>
  );
  const view = render(paint(page()));
  fireEvent.click(screen.getByRole('button', { name: 'Copy activity' }));
  await waitFor(() => expect(exportText).toHaveBeenCalledTimes(1));
  const latest = page();
  latest.history!.revision++;
  view.rerender(paint(latest));
  expect(exportText.mock.calls[0][2].aborted).toBe(true);
  finish('ACTIVITY\n\nOld history');
  await waitFor(() => expect(screen.queryByRole('button', { name: 'Copying…' })).toBeNull());
  expect(screen.getByRole('button', { name: 'Copy activity' })).toBeEnabled();
  expect(writeText).not.toHaveBeenCalled();
});

it('keeps grouped rows and disclosures on a failed read, then retries', async () => {
  const load = vi.fn(async (id, after, q) => groupPage(id, after, q));
  load.mockRejectedValueOnce(new Error('History unavailable'));
  render(
    <ActivityHistoryContext.Provider value={{ load }}>
      <ActivityPanel activity={ids.map((id) => groupPage(id))} />
    </ActivityHistoryContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(await screen.findByRole('alert')).toHaveTextContent('History unavailable');
  fireEvent.click(screen.getByRole('button', { name: /Read ×6/ }));
  expect(document.querySelectorAll('[data-activity-row]')).toHaveLength(6);
  fireEvent.click(screen.getByRole('button', { name: 'Reload operations' }));
  expect(await screen.findByText('review-3-3.clj')).toBeVisible();
  expect(screen.queryByRole('alert')).toBeNull();
  expect(screen.getByRole('button', { name: /Read ×7/ })).toHaveAttribute('aria-expanded', 'true');
});

it('keeps one band open and aborts stale grouped work when a live history settles', async () => {
  const activities = ids.map((id) => groupPage(id));
  activities[2].state = 'running';
  activities[2].counts = { running: 1, succeeded: 2, failed: 0, cancelled: 0 };
  let complete: (result: ReturnType<typeof groupPage>) => void = () => {};
  const load = vi.fn(
    (_id: string, _after: number, _q: string, _signal: AbortSignal) =>
      new Promise<ReturnType<typeof groupPage>>((resolve) => {
        complete = resolve;
      }),
  );
  const paint = (receipts: typeof activities) => (
    <ActivityHistoryContext.Provider value={{ load }}>
      <ActivityPanel activity={receipts} />
    </ActivityHistoryContext.Provider>
  );
  const view = render(paint(activities));
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(screen.getByRole('button', { name: 'Collapse Activity' })).toHaveTextContent('1 running');
  expect(await screen.findByRole('status')).toHaveTextContent('Loading operations');
  const settled = structuredClone(activities);
  settled[2].history!.revision = 2;
  settled[2].state = 'failed';
  settled[2].counts = { running: 0, succeeded: 1, failed: 1, cancelled: 1 };
  settled[2].rows[0].state = 'failed';
  settled[2].rows[1].state = 'cancelled';
  view.rerender(paint(settled));
  expect(load.mock.calls[0][3].aborted).toBe(true);
  expect(load).toHaveBeenCalledTimes(2);
  complete(groupPage(ids[2], 2));
  await waitFor(() => expect(screen.queryByRole('status')).toBeNull());
  expect(screen.getByRole('button', { name: 'Collapse Activity' })).toHaveTextContent(
    '7 operations · 1 failed · 1 cancelled',
  );
  expect(screen.getAllByRole('list', { name: 'Operation groups' })).toHaveLength(1);
  expect(screen.getByRole('button', { name: /Read ×7/ })).toBeVisible();
});

it('reads every retained page to the tail with no control to press', async () => {
  const load = vi.fn(async (_id: string, after: number) => page(after));
  render(
    <ActivityHistoryContext.Provider value={{ load }}>
      <ActivityPanel activity={page()} />
    </ActivityHistoryContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(await screen.findByText('Operation 160')).toBeVisible();
  expect(screen.getByText('Operation 1')).toBeVisible();
  expect(screen.getByText('Operation 159')).toBeVisible();
  expect(document.querySelectorAll('[data-activity-row]')).toHaveLength(160);
  expect(load.mock.calls.map(([, after]) => after)).toEqual([32, 64, 96, 128]);
  expect(screen.queryByLabelText('Show more operations')).toBeNull();
  expect(screen.queryByLabelText('Show earlier operations')).toBeNull();
  expect(screen.queryByRole('status')).toBeNull();
});

it.each(['cursor', 'id', 'after'])(
  'rejects a changed %s without dropping current rows and offers a reload',
  async (field) => {
    let broken = true;
    const load = vi.fn(async (_id: string, after: number) => {
      const result = page(after);
      if (after === 32 && broken) {
        broken = false;
        if (field === 'cursor') result.history!.next_after = after;
        if (field === 'id') result.history!.id = ids[0];
        if (field === 'after') result.history!.after = 0;
      }
      return result;
    });
    render(
      <ActivityHistoryContext.Provider value={{ load }}>
        <ActivityPanel activity={page()} />
      </ActivityHistoryContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    expect(await screen.findByRole('alert')).toHaveTextContent('Activity changed');
    expect(screen.getByText('Operation 1')).toBeVisible();
    expect(screen.queryByText('Operation 64')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Reload operations' }));
    expect(await screen.findByText('Operation 160')).toBeVisible();
    expect(screen.queryByRole('alert')).toBeNull();
  },
);

// A run that grows while its tail is read is not a changed history: pages are keyset ranges.
it('reads a live history whose revision moves while the tail loads', async () => {
  const load = vi.fn(async (_id: string, after: number) => {
    const result = page(after);
    result.history!.revision += after / 32;
    return result;
  });
  render(
    <ActivityHistoryContext.Provider value={{ load }}>
      <ActivityPanel activity={page()} />
    </ActivityHistoryContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(await screen.findByText('Operation 160')).toBeVisible();
  expect(screen.queryByRole('alert')).toBeNull();
});

it('aborts a pending read when unmounted', () => {
  const load = vi.fn(
    (_id: string, _after: number, _q: string, _signal: AbortSignal) =>
      new Promise<ReturnType<typeof page>>(() => {}),
  );
  const view = render(
    <ActivityHistoryContext.Provider value={{ load }}>
      <ActivityPanel activity={page()} />
    </ActivityHistoryContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  view.unmount();
  expect(load.mock.calls[0][3].aborted).toBe(true);
});

// The band keeps what it has read; a live revision re-reads the tail behind those rows.
it('keeps every loaded operation while a live revision re-reads the tail', async () => {
  const source = { load: vi.fn(async (_id: string, after: number) => page(after)) };
  const paint = (activity: ReturnType<typeof page>) => (
    <ActivityHistoryContext.Provider value={source}>
      <ActivityPanel activity={activity} />
    </ActivityHistoryContext.Provider>
  );
  const view = render(paint(page()));
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(await screen.findByText('Operation 160')).toBeVisible();
  const updated = page();
  updated.history!.revision = 2;
  view.rerender(paint(updated));
  expect(screen.getByText('Operation 1')).toBeVisible();
  expect(screen.getByText('Operation 160')).toBeVisible();
  expect(screen.queryByRole('status')).toBeNull();
  await waitFor(() => expect(source.load).toHaveBeenCalledTimes(8));
  expect(screen.getByText('Operation 160')).toBeVisible();
});

// #212: grouping is presentation, not another retained invocation or a lost outcome.
it('reads grouped invocations through tail failures and cancellations', async () => {
  const grouped = (after = 0) => {
    const result = page(after);
    result.rows = [
      {
        ...result.rows[0],
        id: `group-${after}`,
        operation: `bash-${after}`,
        presentation: undefined,
        state: after === 128 ? 'failed' : 'succeeded',
        children: result.rows,
      },
    ];
    return result;
  };
  const load = vi.fn(async (_id: string, after: number) => grouped(after));
  render(
    <ActivityHistoryContext.Provider value={{ load }}>
      <ActivityPanel activity={grouped()} />
    </ActivityHistoryContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  await waitFor(() => expect(load).toHaveBeenCalledTimes(4));
  // A page that ended badly keeps its own children until the reader opens that step.
  fireEvent.click(
    document.querySelector<HTMLElement>(
      '[data-activity-row="0:group-128"] [data-disclosure-toggle]',
    )!,
  );
  expect(screen.getByText('Operation 159')).toBeVisible();
  expect(screen.getByText('Operation 160')).toBeVisible();
  expect(screen.queryByText('Operation 1')).toBeNull();
  expect(grouped(128).rows[0].children?.slice(-2).map((row) => row.state)).toEqual([
    'failed',
    'cancelled',
  ]);
});
