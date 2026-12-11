/** The TypeScript materializer against `internal.view.materializer` laws. */
import { describe, expect, it, vi } from 'vitest';
import fixture from './live-view.fixture.json';
import legacyCanvas from '../../../../contract/fixtures/legacy-canvas-record.json';
import canonical from '../../../../contract/fixtures/view.json';
import primitives from '../../../../contract/fixtures/live-primitives.json';
import liveChecks from '../../../../contract/fixtures/live-view-checks.json';
import tableOrder from '../../../../contract/fixtures/table-order.json';
import viewSchema from '../../../../contract/schema/view.json';
import {
  appSummary,
  applyLivePatch,
  isLiveContainer,
  applyLiveViewEvent,
  isLiveViewEvent,
  liveFraction,
  livePercent,
  liveRecordFromText,
  liveViewFromWire,
  liveViewsFromWire,
  orderedRows,
  staleLiveViews,
  timelineGeometry,
  timelineStill,
  LIVE_LOG_WINDOW,
  LIVE_NODE_TYPES,
  LIVE_OPS,
  type LiveInputNode,
  type LiveNode,
  type LiveView,
} from './live-view';
import { LIVE_VOCABULARY } from './live-vocabulary.generated';
import type { SseEvent } from './types';
import {
  VIEW_CLOSE_EVENT,
  VIEW_OPEN_EVENT,
  VIEW_PATCH_EVENT,
  isViewEvent,
} from './view';

it('restores separate canvas ids in old view records before it applies a new patch', () => {
  const read = (frames: unknown[]) => liveRecordFromText(frames.map((frame) => JSON.stringify(frame)).join('\n'))?.view;
  const check = (view: LiveView | undefined) => {
    const board = view?.nodes[0];
    if (board?.type !== 'canvas') throw new Error('Expected a canvas');
    expect(view?.seq).toBe(legacyCanvas.expect.seq);
    expect(board.cards.map(({ id }) => id)).toEqual(legacyCanvas.expect.card_ids);
    expect(board.selected_ids).toEqual(legacyCanvas.expect.selected_ids);
    expect(board.threads).toEqual([legacyCanvas.expect.thread]);
    expect(view?.submissions?.[0].comments).toEqual([legacyCanvas.expect.comment]);
  };
  check(read(legacyCanvas.old));
  check(read([...legacyCanvas.old, legacyCanvas.seal]));
  const continued = read([...legacyCanvas.old, legacyCanvas.new]);
  expect(continued?.seq).toBe(legacyCanvas.new.patch.seq);
  const board = continued?.nodes[0];
  if (board?.type !== 'canvas') throw new Error('Expected a canvas');
  expect(board.cards.map(({ id }) => id)).toEqual(legacyCanvas.expect.card_ids);
  expect(board.threads).toEqual([]);
});

it('keeps the canvas item of a delivered receipt comment', () => {
  const view = liveViewFromWire({ ...canonical.live, submissions: [{
    id: 'send-1', idempotency_key: 'once', status: 'delivered', created_at: 1, updated_at: 2,
    comments: [{ node_id: 'board', thread_id: 'thread', message_id: 'message', item_id: 'card', body: 'Check this.' }],
  }] });
  expect(view?.submissions?.[0]?.comments?.[0]).toMatchObject({ item_id: 'card' });
});

it('keeps a saved canvas picture with blank alt text', () => {
  const view = liveViewFromWire({ ...canonical.live, nodes: [{
    id: 'board', type: 'canvas', cards: [{
      id: 'card', title: 'Plan', picture: { media_type: 'image/png', data: 'AA==', alt: '   ' },
    }],
  }] });
  expect(view?.nodes[0]).toMatchObject({
    cards: [{ picture: { data: 'AA==', alt: expect.stringMatching(/\S/) } }],
  });
});

it('materializes the canonical SDK live View lifecycle', () => {
  const opened = liveViewFromWire(canonical.live);
  expect(opened?.id).toBe('live-one');
  if (!opened) throw new Error('canonical live View must be paintable');
  const patched = applyLivePatch(opened, {
    type: VIEW_PATCH_EVENT,
    kind: 'live',
    view_id: canonical.live.id,
    first_seq: 1,
    patch: canonical.patch,
  });
  expect(patched.nodes[0]).toMatchObject({
    id: 'status',
    text: 'Done',
    tone: 'ok',
  });
  expect(patched.nodes).toEqual(canonical.result.view.nodes);
});

/** The engine's own fixture, read the way the section reads a snapshot. */
function opened(): LiveView {
  const view = liveViewFromWire(fixture);
  if (!view) throw new Error('the engine fixture must be paintable');
  return view;
}

/** One coalesced patch frame, shaped exactly as the gateway publishes it. */
function frame(view: LiveView, seq: number, ops: unknown[], firstSeq = seq): SseEvent {
  return {
    type: VIEW_PATCH_EVENT,
    kind: 'live',
    view_id: view.id,
    first_seq: firstSeq,
    patch: { view_id: view.id, seq, ops },
  };
}

it('shows the status that replaced an invalid canvas declaration', () => {
  const invalid = liveChecks.cases.find(({ name }) => name === 'a canvas rejects an unknown flow');
  if (!invalid) throw new Error('Missing canvas fault in the shared fixture.');
  const [id] = invalid.expect.cards;
  const [text] = invalid.expect.text;
  const status = { id, type: 'status', tone: 'error', text };
  const view = liveViewFromWire({ id: 'v', title: 'Board', nodes: [status] });
  expect(view?.nodes[0]).toMatchObject(status);
});

function patched(view: LiveView, seq: number, ops: unknown[], firstSeq = seq): LiveView {
  return applyLivePatch(view, frame(view, seq, ops, firstSeq));
}

/** Every node the view PAINTS, rows flattened — the engine's own `live/leaf-nodes`. */
function leaves(nodes: LiveNode[]): LiveNode[] {
  return nodes.flatMap((node) => (isLiveContainer(node) ? leaves(node.children) : [node]));
}

function nodeOfType<K extends LiveNode['type']>(
  view: LiveView,
  id: string,
  type: K,
): Extract<LiveNode, { type: K }> {
  const found = [...view.nodes, ...leaves(view.nodes)].find((node) => node.id === id);
  if (!found || found.type !== type) throw new Error(`the view has no ${type} node ${id}`);
  return found as Extract<LiveNode, { type: K }>;
}

const ids = (view: LiveView) => view.nodes.map((node) => node.id);

describe('a live view read off the wire', () => {
  it('reads the engine fixture node for node, in the order it was declared', () => {
    const view = opened();
    expect(view.title).toBe('Fleet scan');
    expect(ids(view)).toEqual(['now', 'swept', 'score', 'phases', 'tail', 'reading', 'links']);
    expect(view.nodes.map((node) => node.type)).toEqual([
      'status',
      'progress',
      'list',
      'steps',
      'log',
      'flex',
      'link',
    ]);
    expect(nodeOfType(view, 'hosts', 'table').rows.map((row) => row.id)).toEqual(['db-1', 'db-2']);
    expect(nodeOfType(view, 'score', 'list').items[0]).toMatchObject({
      id: 'critical',
      detail: '1',
      tone: 'error',
    });
  });

  it('renames a sound without replacing either version', () => {
    const view = liveViewFromWire(primitives)!;
    const chime = primitives.nodes.find((node) => node.id === 'chime-change')!;
    const updated = patched(view, 1, [{
      op: 'set', node_id: chime.id, label: 'Renamed chime', data: 'AAAA', before: null,
    }]);
    expect(nodeOfType(updated, chime.id, 'media')).toMatchObject({
      label: 'Renamed chime', data: chime.data, before: chime.before,
    });
  });

  // WHERE a node stands is the run's declaration, carried by no op: a view lays
  // itself out with the FORM's own group, so both surfaces put the same sentence
  // beside the same table and neither guesses.
  it('reads a grid with its column cap and a wrap row from the contract', () => {
    const view = liveViewFromWire({
      ...fixture,
      nodes: [
        {
          id: 'board',
          type: 'grid',
          columns: 3,
          min_width: 'xs',
          children: [{ id: 'a', type: 'paragraph', text: 'A' }],
        },
        {
          id: 'actions',
          type: 'flex',
          direction: 'row',
          is_wrapping: true,
          children: [{ id: 'go', type: 'button', title: 'Go' }],
        },
        {
          id: 'unknown',
          type: 'flex',
          direction: 'diagonal',
          children: [{ id: 'b', type: 'paragraph', text: 'B' }],
        },
      ],
    });
    if (!view) throw new Error('the layout view must be paintable');
    const [board, actions, unknown] = view.nodes;
    expect(board).toMatchObject({ type: 'grid', columns: 3, min_width: 'xs' });
    expect(actions).toMatchObject({ direction: 'row', is_wrapping: true });
    expect(unknown).toMatchObject({ direction: 'column' });
  });

  it('reads the row that stands two nodes side by side', () => {
    const view = opened();
    const row = nodeOfType(view, 'reading', 'flex');
    expect(row.direction).toBe('row');
    expect(row.children.map((node) => node.id)).toEqual(['hosts', 'why']);
    expect(ids(view)).not.toContain('hosts');
    expect(leaves(view.nodes).map((node) => node.id)).toContain('why');
  });

  // Issue #430: the wire variant of a button gave the app no rank to paint.
  it('reads a button variant and paints an absent or unknown one as secondary', () => {
    const view = liveViewFromWire({
      ...fixture,
      nodes: [
        { id: 'save', type: 'button', label: 'Save', variant: 'primary' },
        { id: 'drop', type: 'button', label: 'Drop', variant: 'destructive' },
        { id: 'skip', type: 'button', label: 'Skip' },
        { id: 'odd', type: 'button', label: 'Odd', variant: 'danger' },
      ],
    });
    const variants = view?.nodes.map((node) => (node.type === 'button' ? node.variant : null));
    expect(variants).toEqual(['primary', 'destructive', 'secondary', 'secondary']);
  });

  // An app that paints half a node paints a lie. A node it cannot read is
  // dropped, and a view with nothing left to paint is not a view.
  it('drops what it cannot paint instead of guessing', () => {
    const view = liveViewFromWire({
      ...fixture,
      nodes: [
        { id: 'now', type: 'hologram' },
        { type: 'status', text: 'unnamed' },
        fixture.nodes[0],
      ],
    });
    expect(view && ids(view)).toEqual(['now']);
    expect(liveViewFromWire({ ...fixture, id: '' })).toBeNull();
    expect(liveViewFromWire({ ...fixture, nodes: [] })).toBeNull();
    expect(liveViewsFromWire([fixture, { id: 'x' }]).map((one) => one.title)).toEqual([
      'Fleet scan',
    ]);
  });
});

describe('a patch frame', () => {
  it('upserts keyed items in the slot the eye left them in', () => {
    const view = patched(opened(), 1, [
      {
        op: 'append',
        node_id: 'hosts',
        rows: [
          { id: 'db-3', cells: ['db-3', 'clean', '0'], tone: 'ok' },
          { id: 'db-2', cells: ['db-2', 'patched', '0'], tone: 'ok' },
        ],
      },
    ]);
    const table = nodeOfType(view, 'hosts', 'table');
    expect(table.rows.map((row) => row.id)).toEqual(['db-1', 'db-2', 'db-3']);
    expect(table.rows[1].cells[1]).toBe('patched');
    expect(table.rows[1].tone).toBe('ok');
    expect(view.seq).toBe(1);
  });

  // A group is a DECLARATION, not a row: a second one MERGES into the first, so
  // re-toning a group mid-run cannot drop the label it was declared with.
  it('merges a group declaration instead of replacing it', () => {
    const view = patched(opened(), 1, [
      {
        op: 'append',
        node_id: 'hosts',
        groups: [{ id: 'db', label: 'Databases', order: 2, is_open: true }],
      },
      { op: 'append', node_id: 'hosts', groups: [{ id: 'db', tone: 'error' }] },
    ]);
    expect(nodeOfType(view, 'hosts', 'table').groups).toEqual([
      { id: 'db', label: 'Databases', order: 2, is_open: true, tone: 'error' },
    ]);
  });

  // A live view shows the whole log: `window_lines` bounds what the MODEL reads of
  // it, never what a panel keeps of what it was sent.
  it('keeps every line it is sent and counts the record with it', () => {
    const before = nodeOfType(opened(), 'tail', 'log');
    const arriving = Array.from({ length: LIVE_LOG_WINDOW }, (_, at) => `line ${at}`);
    const view = patched(opened(), 1, [{ op: 'append', node_id: 'tail', lines: arriving }]);
    const log = nodeOfType(view, 'tail', 'log');
    expect(log.lines.length).toBe(before.lines.length + LIVE_LOG_WINDOW);
    expect(log.lines[0]).toBe(before.lines[0]);
    expect(log.lines.at(-1)).toBe(`line ${LIVE_LOG_WINDOW - 1}`);
    expect(log.total_lines).toBe(LIVE_LOG_WINDOW + 2);
  });

  // `clear` is a PHOTOGRAPH: the window and the record both start again, because
  // `live-sink/log-range` cannot serve what came before a clear either.
  it('starts a log record over when the pane is cleared', () => {
    const log = nodeOfType(patched(opened(), 1, [{ op: 'clear', node_id: 'tail' }]), 'tail', 'log');
    expect(log.lines).toEqual([]);
    expect(log.total_lines).toBe(0);
  });

  it('merges what `set` carries and leaves the rest of the node alone', () => {
    const status = nodeOfType(
      patched(opened(), 1, [{ op: 'set', node_id: 'now', text: 'Scanning db-3' }]),
      'now',
      'status',
    );
    expect(status.text).toBe('Scanning db-3');
    expect(status.tone).toBe('running');
    expect(status.detail).toBe('host 2 of 3');
  });

  it('reads and replaces the file previews of a diff', () => {
    const image = primitives.nodes.find((node) => node.id === 'logo-change')!;
    const sound = primitives.nodes.find((node) => node.id === 'chime-change')!;
    const previews = [{ path: 'logo.png', node: image }, { path: 'chime.wav', node: sound }];
    const view = liveViewFromWire({
      id: 'review-view', title: 'Review',
      nodes: [{ id: 'diff', type: 'diff', patch: '', previews }],
    })!;
    expect(nodeOfType(view, 'diff', 'diff')).toMatchObject({ previews });

    const next = [{ path: 'new.wav', node: sound }];
    const replaced = patched(view, 1, [{ op: 'set', node_id: 'diff', previews: next }]);
    expect(nodeOfType(replaced, 'diff', 'diff')).toMatchObject({ previews: next });
    const cleared = patched(replaced, 2, [{ op: 'set', node_id: 'diff', previews: [] }]);
    expect(nodeOfType(cleared, 'diff', 'diff')).toMatchObject({ previews: [] });
  });

  // The review app keeps its toolbar inside the diff: a frame that renames one of
  // those buttons must reach it, and a toolbar holds no other node kind.
  it('patches a button in the toolbar of a diff and drops other toolbar nodes', () => {
    const raw = liveViewFromWire({
      id: 'review-view',
      title: 'Review',
      nodes: [
        {
          id: 'diff',
          type: 'diff',
          patch: '',
          children: [
            { id: 'full', type: 'button', label: 'Full files' },
            { id: 'note', type: 'text', text: 'not a command' },
          ],
        },
      ],
    });
    if (!raw) throw new Error('the diff must be paintable');
    const diff = nodeOfType(raw, 'diff', 'diff');
    expect(diff.children?.map((node) => node.id)).toEqual(['full']);
    const renamed = patched(raw, 1, [{ op: 'set', node_id: 'full', label: 'Changes only' }]);
    expect(nodeOfType(renamed, 'diff', 'diff').children?.[0]).toMatchObject({ label: 'Changes only' });
  });

  it('keeps selected table ids inside the rows that still exist', () => {
    const raw = liveViewFromWire({
      id: 'selection-view',
      title: 'CI',
      nodes: [
        {
          id: 'jobs',
          type: 'table',
          columns: [{ id: 'job', label: 'Job' }],
          rows: [
            { id: 'a', cells: ['A'] },
            { id: 'b', cells: ['B'] },
          ],
          is_selectable: true,
          selected_ids: ['b', 'missing', 'b'],
        },
      ],
    });
    if (!raw) throw new Error('the selectable table must be paintable');

    expect(nodeOfType(raw, 'jobs', 'table').selected_ids).toEqual(['b']);
    const selected = patched(raw, 1, [{ op: 'set', node_id: 'jobs', selected_ids: ['a', 'b'] }]);
    expect(nodeOfType(selected, 'jobs', 'table').selected_ids).toEqual(['a', 'b']);
    const removed = patched(selected, 2, [{ op: 'remove', node_id: 'jobs', item_ids: ['a'] }]);
    expect(nodeOfType(removed, 'jobs', 'table').selected_ids).toEqual(['b']);
    const cleared = patched(removed, 3, [{ op: 'clear', node_id: 'jobs' }]);
    expect(nodeOfType(cleared, 'jobs', 'table').selected_ids).toEqual([]);
  });

  // #428: a refresh replaces every row at once and keeps a selected row that comes back.
  it('replaces every table row and keeps selection only for rows that remain', () => {
    const raw = liveViewFromWire({
      id: 'replace-view',
      title: 'Chats',
      nodes: [
        {
          id: 'jobs',
          type: 'table',
          columns: [{ id: 'job', label: 'Job' }],
          rows: [
            { id: 'a', cells: ['A'] },
            { id: 'b', cells: ['B'] },
          ],
          is_selectable: true,
          selected_ids: ['a', 'b'],
        },
      ],
    });
    if (!raw) throw new Error('the selectable table must be paintable');

    const replaced = patched(raw, 1, [
      {
        op: 'replace',
        node_id: 'jobs',
        rows: [
          { id: 'c', cells: ['C'] },
          { id: 'b', cells: ['B*'] },
        ],
      },
    ]);
    const table = nodeOfType(replaced, 'jobs', 'table');
    expect(table.rows.map((row) => [row.id, row.cells])).toEqual([
      ['c', ['C']],
      ['b', ['B*']],
    ]);
    expect(table.selected_ids).toEqual(['b']);
    const emptied = patched(replaced, 2, [{ op: 'replace', node_id: 'jobs', rows: [] }]);
    expect(nodeOfType(emptied, 'jobs', 'table').rows).toEqual([]);
  });

  it('removes named items and leaves the unnamed ones standing', () => {
    const view = patched(opened(), 1, [
      { op: 'remove', node_id: 'hosts', item_ids: ['db-1', 'never-here'] },
    ]);
    expect(nodeOfType(view, 'hosts', 'table').rows.map((row) => row.id)).toEqual(['db-2']);
  });

  it('inserts a node after the one the op names, and drops one by id', () => {
    const view = patched(opened(), 1, [
      {
        op: 'add-node',
        after: 'now',
        node_spec: { id: 'queued', type: 'status', text: 'Queued' },
      },
      { op: 'remove-node', node_id: 'links' },
    ]);
    expect(ids(view)).toEqual(['now', 'queued', 'swept', 'score', 'phases', 'tail', 'reading']);
    // A newcomer lands in the list its sibling lives in, so naming a node inside
    // a row grows THAT row and not the column the view itself stands in.
    const grown = patched(view, 2, [
      {
        op: 'add-node',
        after: 'hosts',
        node_spec: { id: 'note', type: 'status', text: 'db-2 only' },
      },
    ]);
    expect(nodeOfType(grown, 'reading', 'flex').children.map((node) => node.id)).toEqual([
      'hosts',
      'note',
      'why',
    ]);
    // …and dropping a row takes the nodes it arranges with it.
    const dropped = patched(view, 2, [{ op: 'remove-node', node_id: 'reading' }]);
    expect(leaves(dropped.nodes).map((node) => node.id)).toEqual([
      'now',
      'queued',
      'swept',
      'score',
      'phases',
      'tail',
    ]);
  });

  it('appends an accepted node without reading IDs of unrelated nodes', () => {
    const view = opened();
    const held = view.nodes[0];
    const readId = vi.fn(() => 'held');
    const unchanged = { ...held, get id() { return readId(); } };
    const changed = patched({ ...view, nodes: [unchanged] }, view.seq + 1, [
      { op: 'add-node', node_spec: { id: 'notice', type: 'status', text: 'Ready' } },
    ]);
    expect(changed.nodes[0]).toBe(unchanged);
    expect(changed.nodes[1].id).toBe('notice');
    expect(readId).not.toHaveBeenCalled();
  });

  // The journal is re-read on every reconnect, so the same frame arrives twice.
  // Folding it twice would append the same rows again.
  it('drops a frame that does not advance the picture', () => {
    const view = patched(opened(), 1, [{ op: 'set', node_id: 'now', text: 'Scanning db-3' }]);
    expect(
      applyLivePatch(view, frame(view, 1, [{ op: 'set', node_id: 'now', text: 'again' }])),
    ).toBe(view);
  });

  // The frame still ADVANCES the picture even when every op named something it
  // does not have: a seq that stood still would make the next frame look like a
  // gap. What must not move is the nodes — the section paints the same list.
  it('leaves the nodes untouched when an op names something it has never seen', () => {
    const view = opened();
    for (const op of [
      { op: 'set', node_id: 'ghost', text: 'x' },
      { op: 'remove-node', node_id: 'ghost' },
      { op: 'detonate', node_id: 'now' },
    ]) {
      const after = patched(view, 1, [op]);
      expect(after.nodes).toBe(view.nodes);
      expect(after.seq).toBe(1);
    }
  });

  // A frame whose range starts past this picture's seq means frames were LOST.
  // Painting it anyway would show a table with a row missing and say nothing.
  it('marks the picture stale when the range skipped a frame', () => {
    const view = patched(opened(), 4, [{ op: 'set', node_id: 'now', text: 'Scanning db-3' }], 3);
    expect(view.is_stale).toBe(true);
    expect(view.seq).toBe(0);
    expect(nodeOfType(view, 'now', 'status').text).toBe('Scanning db-2');
    expect(staleLiveViews([opened(), view]).map((one) => one.id)).toEqual([view.id]);
  });

  it('does not duplicate lines when a coalesced canvas update overlaps a reconnect snapshot', () => {
    const view = liveViewFromWire({
      id: 'app', title: 'Build', seq: 1, nodes: [
        { id: 'board', type: 'canvas', cards: [{ id: 'plan', title: 'Plan' }] },
        { id: 'tail', type: 'log', lines: ['Planning'] },
      ],
    });
    if (!view) throw new Error('Expected a view');
    const overlap = patched(view, 2, [
      { op: 'append', node_id: 'tail', lines: ['Planning', 'Building'] },
      { op: 'append', node_id: 'board', cards: [{ id: 'build', title: 'Build' }] },
    ], 1);
    expect(nodeOfType(overlap, 'tail', 'log').lines).toEqual(['Planning']);
    expect(overlap.is_stale).toBe(true);
    expect(overlap.seq).toBe(1);
  });

  it('folds a coalesced range that carries on where the picture stands', () => {
    const view = patched(opened(), 4, [{ op: 'set', node_id: 'now', text: 'Scanning db-3' }], 1);
    expect(view.is_stale).toBeUndefined();
    expect(view.seq).toBe(4);
  });

  // Report: each step sent the whole patch of a review to a phone that did not show
  // the review. The gateway now leaves out a large app patch (`is_elided`).
  it('marks an opened app stale after an elided frame, and leaves a list entry as it is', () => {
    const app: LiveView = { ...opened(), placement: 'attachment' };
    const elided: SseEvent = {
      type: VIEW_PATCH_EVENT,
      kind: 'live',
      view_id: app.id,
      first_seq: 1,
      is_elided: true,
      last_seq: 1,
    };
    expect(applyLivePatch(app, elided).is_stale).toBe(true);
    // A replayed frame is not news.
    const read = { ...app, seq: 1 };
    expect(applyLivePatch(read, elided)).toBe(read);
    const entry = appSummary(app);
    expect(entry.nodes).toEqual([]);
    expect(applyLivePatch(entry, elided)).toBe(entry);
    expect(applyLivePatch(entry, frame(app, 1, [{ op: 'set', node_id: 'now', text: 'Scanning db-3' }]))).toBe(entry);
  });

  // The composer shows the comments of a list entry. A patch that can change them
  // makes the entry stale, so the list is read again.
  it('reads a list entry again when a patch changes its comments', () => {
    const entry = appSummary({ ...opened(), placement: 'attachment' });
    const thread = { id: 't1', anchor: { path: 'a.txt', side: 'new', line: 2 }, messages: [], draft: 'Rename' };
    expect(applyLivePatch(entry, frame(entry, 1, [{ op: 'thread', node_id: 'review', thread }])).is_stale).toBe(true);
    const held = { ...entry, drafts: [{ node_id: 'review', thread_id: 't1', body: 'Rename' }] };
    expect(applyLivePatch(held, frame(held, 1, [{ op: 'remove', node_id: 'review', item_ids: ['t1'] }])).is_stale).toBe(true);
    expect(applyLivePatch(held, frame(held, 1, [{ op: 'set', node_id: 'now', text: 'x' }]))).toBe(held);
  });

  // Report: an opened review read its whole view again after each change of one
  // file. A read with `since` now gives the long patch as edits of the held string.
  it('folds a frame with a splice into the long string that the view holds', () => {
    const { base, target, frame: delta } = canonical.delta;
    const app = liveViewFromWire({
      id: 'live-one',
      title: 'Review',
      placement: 'attachment',
      seq: 1,
      nodes: [{ id: 'change', type: 'diff', patch: base, new_revision: 'fff0001' }],
    });
    if (!app) throw new Error('the app must be paintable');
    const patched = applyLivePatch(app, delta);
    expect(patched.seq).toBe(2);
    expect(patched.nodes[0]).toMatchObject({ patch: target, new_revision: 'fff0002' });
    // The edits are for one string only: a view with another string reads the view.
    const other = { ...app, nodes: [{ ...app.nodes[0], patch: `${base}+more\n` } as LiveNode] };
    expect(applyLivePatch(other, delta).is_stale).toBe(true);
    expect(applyLivePatch({ ...app, nodes: [] }, delta).is_stale).toBe(true);
  });

  // Report: a review that changed its threads added its diff again, and the reader
  // took the whole view. The splice of an added node has its own `node_id`.
  it('folds a frame that adds a node again with the long string as edits', () => {
    const fold = canonical.delta_fold;
    const app = liveViewFromWire({ title: 'Review', placement: 'attachment', ...fold.view });
    if (!app) throw new Error('the app must be paintable');
    const whole = applyLivePatch(app, { first_seq: fold.frame.first_seq, patch: fold.patch });
    const patched = applyLivePatch(app, fold.frame);
    expect(patched.is_stale).toBeUndefined();
    expect(patched).toEqual(whole);
    expect(patched.nodes[0]).toMatchObject({ patch: fold.patch.ops[2].patch, label: 'Again' });
    const other = { ...app, nodes: [{ ...app.nodes[0], patch: 'other' } as LiveNode] };
    expect(applyLivePatch(other, fold.frame).is_stale).toBe(true);
  });

  // Without this, a session list that asks for summaries shows no app at all.
  it('keeps an app that a list sends without its body', () => {
    const entry = liveViewFromWire({ id: 'app-1', title: 'Review', placement: 'attachment', icon: 'review', seq: 4, is_summary: true });
    expect(entry).toMatchObject({ id: 'app-1', nodes: [], is_summary: true, icon: 'review', seq: 4 });
  });
});

describe('the three session events', () => {
  const other: SseEvent = { type: 'turn.delta' };

  it('accepts the shared lifecycle only for the live capability', () => {
    const events = [VIEW_OPEN_EVENT, VIEW_PATCH_EVENT, VIEW_CLOSE_EVENT].map((type): SseEvent => ({
      type,
      kind: 'live',
    }));
    expect(events.map(isViewEvent)).toEqual([true, true, true]);
    expect(events.map(isLiveViewEvent)).toEqual([true, true, true]);
    expect(isLiveViewEvent({ type: VIEW_OPEN_EVENT, kind: 'input' })).toBe(false);
    expect(isLiveViewEvent(other)).toBe(false);
  });

  it('opens once, however many times the frame arrives', () => {
    const open: SseEvent = {
      type: VIEW_OPEN_EVENT,
      kind: 'live',
      view_id: fixture.id,
      view: fixture,
    };
    const once = applyLiveViewEvent([], open);
    const twice = applyLiveViewEvent(once, open);
    expect(once.map((view) => view.id)).toEqual([fixture.id]);
    expect(twice.length).toBe(1);
  });

  // A close removes the view and restores the transcript rows.
  it('drops the view the close event names, and keeps the list identity otherwise', () => {
    const views = applyLiveViewEvent([], {
      type: VIEW_OPEN_EVENT,
      kind: 'live',
      view_id: fixture.id,
      view: fixture,
    });
    expect(
      applyLiveViewEvent(views, {
        type: VIEW_CLOSE_EVENT,
        kind: 'live',
        view_id: fixture.id,
        result: {},
      }),
    ).toEqual([]);
    expect(
      applyLiveViewEvent(views, {
        type: VIEW_CLOSE_EVENT,
        kind: 'live',
        view_id: 'other',
      }),
    ).toBe(views);
    expect(applyLiveViewEvent(views, frame({ ...views[0], id: 'other' }, 1, []))).toBe(views);
    expect(applyLiveViewEvent(views, other)).toBe(views);
  });

  it('folds a patch into the view it names', () => {
    const views = applyLiveViewEvent([], {
      type: VIEW_OPEN_EVENT,
      kind: 'live',
      view_id: fixture.id,
      view: fixture,
    });
    const moved = applyLiveViewEvent(
      views,
      frame(views[0], 1, [{ op: 'set', node_id: 'now', text: 'Scanning db-3' }]),
    );
    expect(nodeOfType(moved[0], 'now', 'status').text).toBe('Scanning db-3');
    expect(moved).not.toBe(views);
  });

  // Protocol 7 retired the settled-Activity-view lifecycle these cases covered: a
  // close frame now simply drops its view, because the form that produced the work
  // carries the terminal snapshot and nothing has to outlive its own close.
});

describe('what a table and a progress state', () => {
  const table = nodeOfType(opened(), 'hosts', 'table');

  it('keeps declared order, reverses for newest-first, and sorts by a column', () => {
    expect(orderedRows(table).map((row) => row.id)).toEqual(['db-1', 'db-2']);
    expect(orderedRows({ ...table, order: 'newest-first' }).map((row) => row.id)).toEqual([
      'db-2',
      'db-1',
    ]);
    expect(
      orderedRows({ ...table, order: { by: 'findings', dir: 'desc' } }).map((row) => row.id),
    ).toEqual(['db-2', 'db-1']);
  });

  // A cell with nothing in it answers no question, so it waits at the end
  // whichever way the order runs — the same rule the engine sorts by.
  it('sorts blanks last and keeps ties in the order they arrived', () => {
    const rows = [
      { id: 'a', cells: ['a', 'clean', ''], tone: 'idle' as const },
      { id: 'b', cells: ['b', 'clean', '2'], tone: 'idle' as const },
      { id: 'c', cells: ['c', 'clean', '2'], tone: 'idle' as const },
    ];
    expect(
      orderedRows({
        ...table,
        rows,
        order: { by: 'findings', dir: 'asc' },
      }).map((row) => row.id),
    ).toEqual(['b', 'c', 'a']);
  });

  it.each(tableOrder.cases)('replays table order: $name', ({ table: wire, expected, ...step }) => {
    const model = liveViewFromWire({ id: 'ranked', title: 'Ranked', nodes: [wire] })!;
    const table = nodeOfType(model, wire.id, 'table');
    const order = step.local ? { by: step.local.by, dir: step.local.dir === 'desc' ? 'desc' : 'asc' } as const : table.order;
    expect(orderedRows({ ...table, order }).map((row) => row.id)).toEqual(expected);
  });

  it('sorts from numeric keys on the wire and never parses cells', () => {
    const model = liveViewFromWire({ id: 'ranked', title: 'Ranked', nodes: [{
      id: 'scores', type: 'table', columns: [{ id: 'score', is_numeric: true }],
      rows: [{ id: 'ten', cells: ['10'], numbers: [10] }, { id: 'two', cells: ['0x2'], numbers: [2] },
        { id: 'missing', cells: ['1'], numbers: [null] }], order: { by: 'score' },
    }] })!;
    const scores = nodeOfType(model, 'scores', 'table');
    expect(orderedRows(scores).map((row) => row.id)).toEqual(['two', 'ten', 'missing']);
    expect(orderedRows({ ...scores, columns: [{ ...scores.columns[0], is_numeric: false }] })
      .map((row) => row.id)).toEqual(['two', 'missing', 'ten']);
  });

  it('takes normalized columns and rows from the table set after authored ops', () => {
    const columns = [{ id: 'score' }];
    const rows = [{ id: 'ten', cells: ['10'] }, { id: 'two', cells: ['2'] }];
    const model = liveViewFromWire({ id: 'ranked', title: 'Ranked', nodes: [{
      id: 'scores', type: 'table', columns, rows: [...rows, { id: 'word', cells: ['none'] }],
      is_selectable: true, selected_ids: ['two'], order: { by: 'score' },
    }] })!;
    const numeric = applyLivePatch(model, { patch: { seq: 1, ops: [
      { op: 'remove', node_id: 'scores', item_ids: ['word'] },
      { op: 'set', node_id: 'scores', columns: [{ id: 'score', is_numeric: true }],
        rows: [{ ...rows[0], numbers: [10] }, { ...rows[1], numbers: [2] }] },
    ] } });
    const scores = nodeOfType(numeric, 'scores', 'table');
    expect(orderedRows(scores).map((row) => row.id)).toEqual(['two', 'ten']);
    expect(scores.selected_ids).toEqual(['two']);
    const text = applyLivePatch(numeric, { patch: { seq: 2, ops: [
      { op: 'set', node_id: 'scores', columns, rows },
    ] } });
    expect(orderedRows(nodeOfType(text, 'scores', 'table')).map((row) => row.id)).toEqual(['ten', 'two']);
  });

  it('compares table text by UTF-16 units and keeps absent cells last in descending order', () => {
    const rows = ['a', 'Z', '\uE000', '😀', ''].map((cell, index) => ({
      id: `${index}`, cells: [cell], tone: 'idle' as const,
    }));
    const by = table.columns[0].id;
    expect(orderedRows({ ...table, rows, order: { by } }).map((row) => row.id)).toEqual(['1', '0', '3', '2', '4']);
    expect(orderedRows({ ...table, rows, order: { by, dir: 'desc' } }).map((row) => row.id)).toEqual(['2', '3', '0', '1', '4']);
  });

  it('is indeterminate until a fraction is knowable', () => {
    expect(liveFraction({ id: 'p', type: 'progress' })).toBeNull();
    expect(liveFraction({ id: 'p', type: 'progress', done: 2, total: 0 })).toBeNull();
    expect(liveFraction({ id: 'p', type: 'progress', done: 2, total: 3 })).toBeCloseTo(2 / 3);
    expect(
      liveFraction({
        id: 'p',
        type: 'progress',
        value: 0.5,
        done: 2,
        total: 3,
      }),
    ).toBe(0.5);
    expect(livePercent(2 / 3)).toBe(67);
  });
});

describe('a scene', () => {
  const view = liveViewFromWire({
    id: 'game',
    title: 'Game',
    nodes: [
      {
        id: 'world',
        type: 'scene',
        width: 16,
        height: 9,
        objects: [{ id: 'ship', mesh: 'cone', x: 8, y: 4, color: '#88C0D0' }],
      },
    ],
  });
  if (!view) throw new Error('a scene view must be paintable');

  // A game tick sends only what moved: the ship must keep its mesh and colour.
  it('merges an object change onto the object and adds a new one from defaults', () => {
    const next = patched(view, 1, [
      {
        op: 'append',
        node_id: 'world',
        meshes: [{ id: 'shard', vertices: [[0, 1, 0], [-1, -1, 0], [1, -1, 0]], faces: [[0, 1, 2]] }],
        objects: [
          { id: 'ship', x: 9 },
          { id: 'rock', mesh: 'shard' },
          { id: 'ghost', x: 1 },
        ],
      },
    ]);
    const world = nodeOfType(next, 'world', 'scene');
    expect(world.objects.map((one) => one.id)).toEqual(['ship', 'rock']);
    expect(world.objects[0]).toMatchObject({ mesh: 'cone', x: 9, y: 4, color: '#88c0d0' });
    expect(world.objects[1]).toMatchObject({ mesh: 'shard', x: 0, scale: 1, color: '#cccccc' });
    expect(world.meshes.map((mesh) => mesh.id)).toEqual(['shard']);
  });
});

/**
 * A record is the only thing a settled view leaves behind, so what it folds back
 * into is the whole contract of re-opening one: the picture the run ENDED on, and
 * the verdict that says how. `view.sink` writes these three lines.
 */
describe('the record of a settled view', () => {
  const openLine = JSON.stringify({ kind: 'open', at: 1, view: fixture });
  const status = (id: string, text: string) => ({
    id,
    type: 'status',
    text,
    tone: 'ok',
  });
  const patchLine = (seq: number, ops: unknown[]) =>
    JSON.stringify({
      kind: 'patch',
      at: 1 + seq,
      patch: { view_id: opened().id, seq, ops },
    });
  const closeLine = (result: Record<string, unknown>) =>
    JSON.stringify({ kind: 'close', at: 99, result });

  it('folds the declared view and every accepted patch, in file order', () => {
    const record = liveRecordFromText(
      [
        openLine,
        patchLine(1, [{ op: 'add-node', node_spec: status('one', 'first') }]),
        patchLine(2, [{ op: 'add-node', node_spec: status('two', 'second') }]),
        '',
      ].join('\n'),
    );
    expect(record?.view.seq).toBe(2);
    expect(ids(record!.view)).toEqual([...ids(opened()), 'one', 'two']);
  });

  it('ignores a recorded addition that repeats a held node ID', () => {
    const record = liveRecordFromText([
      openLine,
      patchLine(1, [{ op: 'add-node', node_spec: status('hosts', 'Duplicate nested ID') }]),
      patchLine(2, [{ op: 'add-node', node_spec: status('one', 'A later valid node') }]),
    ].join('\n'));
    expect(ids(record!.view)).toEqual([...ids(opened()), 'one']);
    expect(record?.view.seq).toBe(2);
  });

  it("takes the verdict's own picture over its replay of the patches", () => {
    // The trailer carries the state the MODEL was handed, so the app shows that
    // one — a record read at its two ends never folded the middle at all.
    const sealed = {
      ...fixture,
      nodes: [status('sealed', 'the run ended here')],
    };
    const record = liveRecordFromText(
      [
        openLine,
        patchLine(1, [{ op: 'add-node', node_spec: status('one', 'first') }]),
        closeLine({
          view_id: opened().id,
          reason: 'completed',
          is_completed: true,
          view: sealed,
        }),
      ].join('\n'),
    );
    expect(ids(record!.view)).toEqual(['sealed']);
    expect(record?.reason).toBe('completed');
    expect(record?.is_completed).toBe(true);
    expect(record?.ended_at).toBe(99);
  });

  it('carries the comment the human left with a stop', () => {
    const record = liveRecordFromText(
      [
        openLine,
        closeLine({
          view_id: opened().id,
          reason: 'interrupted',
          is_completed: false,
          note: 'flaky on rerun',
          view: fixture,
        }),
      ].join('\n'),
    );
    expect(record?.reason).toBe('interrupted');
    expect(record?.is_completed).toBe(false);
    expect(record?.note).toBe('flaky on rerun');
  });

  it('keeps what it managed to read when the record was cut mid-write', () => {
    // A run killed while appending leaves half a line. Everything before it is
    // still the truth, and a view with no trailer simply has no verdict yet.
    const record = liveRecordFromText(
      [
        openLine,
        patchLine(1, [{ op: 'add-node', node_spec: status('one', 'first') }]),
        '{"kind":"patch","at":3,"pat',
      ].join('\n'),
    );
    expect(ids(record!.view)).toEqual([...ids(opened()), 'one']);
    expect(record?.reason).toBeUndefined();
  });

  // Copied verbatim out of a record `view.sink` actually wrote (only the
  // ids are shortened): every key in it is spelled by `gateway/wire`, and a fixture
  // written by hand cannot catch the day that encoder changes its mind.
  it('folds a record the engine really wrote, key for key', () => {
    const record = liveRecordFromText(
      [
        '{"kind":"open","at":1787054624672,"view":{"seq":0,"channel_ids":["tui","app"],"id":"04fb86a2","nodes":[{"id":"tail","type":"log","lines":[],"window_lines":50,"total_lines":0}],"title":"CI","created_at":1787054624668,"session_id":"vis-xval","timeout_ms":0,"description":"cross-validation"}}',
        '{"kind":"patch","at":1787054624675,"patch":{"view_id":"04fb86a2","seq":1,"ops":[{"op":"append","lines":["+ cargo test"],"node_id":"tail"}]}}',
        '{"kind":"close","at":1787054624679,"result":{"view_id":"04fb86a2","is_completed":true,"reason":"completed","is_from_human":false,"view":{"title":"CI","nodes":[{"id":"tail","type":"log","lines":["+ cargo test"],"window_lines":50,"total_lines":1}],"description":"cross-validation"},"artifact_id":"c306b8b8"}}',
      ].join('\n'),
    );
    expect(record?.view.title).toBe('CI');
    expect(record?.reason).toBe('completed');
    expect(record?.is_completed).toBe(true);
    expect(record?.ended_at).toBe(1787054624679);
    const log = nodeOfType(record!.view, 'tail', 'log');
    expect(log.lines).toEqual(['+ cargo test']);
    expect(log.total_lines).toBe(1);
  });

  // Regression, issue td-03e5cf: a settled receipt kept its opening projection
  // because close views intentionally omit immutable metadata. The hydration is
  // what fixes that, and it belongs to every view — protocol 7 left it in place
  // and only took away the classified Activity view it was first reported on.
  it('hydrates a partial close view from the opening declaration', () => {
    const running = {
      id: 'run-1',
      title: 'Build',
      seq: 0,
      nodes: [{ id: 'status', type: 'status', text: 'running', tone: 'running' }],
    };
    const record = liveRecordFromText(
      [
        JSON.stringify({ kind: 'open', at: 1, view: running }),
        closeLine({
          view_id: 'run-1',
          reason: 'completed',
          is_completed: true,
          view: {
            title: 'Build',
            nodes: [{ id: 'status', type: 'status', text: 'succeeded', tone: 'ok' }],
          },
        }),
      ].join('\n'),
    );

    expect(record?.view).toMatchObject({
      id: 'run-1',
      nodes: [{ text: 'succeeded', tone: 'ok' }],
    });
  });
  it('is null when not one line of it is paintable', () => {
    expect(liveRecordFromText('')).toBeNull();
    expect(liveRecordFromText('not json at all')).toBeNull();
    expect(liveRecordFromText(JSON.stringify({ kind: 'open', view: { id: 'x' } }))).toBeNull();
  });
});

// The gate that refuses an older gateway has already run by the time a frame is
// parsed, so a view still wearing the retired vocabulary is a contract violation
// rather than a shape to tolerate: Activity belongs to a form, and a view that
// carries one is not a picture this rail knows how to paint.
describe('a view still wearing the retired Activity vocabulary', () => {
  it('is refused rather than tolerated', () => {
    const view = {
      id: 'v-1',
      title: 'Build',
      nodes: [{ id: 'n1', type: 'status', text: 'go', tone: 'running' }],
    };
    expect(liveViewFromWire(view)).toMatchObject({ id: 'v-1' });
    expect(liveViewFromWire({ ...view, classification: 'activity' })).toBeNull();
    expect(liveViewFromWire({ ...view, activity: { state: 'running' } })).toBeNull();
  });
});

it('keeps #209 log tones aligned through wire parsing, chunk appends and clear', () => {
  const opened = liveViewFromWire({
    id: 'styled',
    title: 'Build',
    seq: 0,
    nodes: [
      {
        id: 'log',
        type: 'log',
        lines: ['first'],
        line_tones: ['running'],
        total_lines: 1,
        window_lines: 2,
      },
    ],
  })!;
  const updated = patched(opened, 1, [
    {
      op: 'append',
      node_id: 'log',
      lines: ['ERROR literal <script>'],
      tone: 'error',
    },
    { op: 'append', node_id: 'log', lines: ['plain'] },
  ]);
  expect(updated.nodes[0]).toMatchObject({
    lines: ['first', 'ERROR literal <script>', 'plain'],
    line_tones: ['running', 'error', null],
    total_lines: 3,
  });
  const cleared = patched(updated, 2, [{ op: 'clear', node_id: 'log' }]);
  expect(cleared.nodes[0]).toMatchObject({ lines: [], total_lines: 0 });
  expect(cleared.nodes[0]).not.toHaveProperty('line_tones', ['error', null]);
});

describe('set-value', () => {
  // The engine answers each accepted change and submit with set-value. The
  // Companion once ignored it, so a submit sent stale values (V, A4 b).
  const form = (): LiveView => {
    const view = liveViewFromWire({
      id: 'form',
      title: 'Deploy',
      seq: 1,
      nodes: [
        { id: 'name', type: 'plaintext', label: 'Service name', value: 'old' },
        {
          id: 'env',
          type: 'select',
          label: 'Environment',
          options: [
            { value: 'staging', label: 'Staging' },
            { value: 'production', label: 'Production' },
          ],
        },
        {
          id: 'box',
          type: 'flex',
          direction: 'column',
          children: [
            {
              id: 'regions',
              type: 'select',
              is_multiple: true,
              label: 'Regions',
              options: [
                { value: 'eu', label: 'EU' },
                { value: 'us', label: 'US' },
              ],
            },
            { id: 'confirm', type: 'checkbox', label: 'Confirm' },
            { id: 'replicas', type: 'range', label: 'Replicas', min: 1, max: 9 },
          ],
        },
        { id: 'token', type: 'password', label: 'Token', is_set: false },
        { id: 'note', type: 'status', text: 'Ready' },
      ],
    });
    if (!view) throw new Error('the form must be paintable');
    return view;
  };
  const patchWith = (view: LiveView, seq: number, ops: Record<string, unknown>[]) =>
    applyLivePatch(view, { type: VIEW_PATCH_EVENT, kind: 'live', view_id: view.id, first_seq: seq, patch: { seq, ops } });
  const input = (view: LiveView, id: string): LiveInputNode => {
    const all = (nodes: LiveNode[]): LiveNode[] =>
      nodes.flatMap((node) => (isLiveContainer(node) ? all(node.children) : [node]));
    const found = all(view.nodes).find((node) => node.id === id);
    if (!found || !('field' in found)) throw new Error(`no input ${id}`);
    return found;
  };

  it('puts the value of each input kind in place, nested ones included', () => {
    const view = patchWith(form(), 2, [
      { op: 'set-value', node_id: 'name', value: 'sdk-api' },
      { op: 'set-value', node_id: 'env', value: 'staging' },
      { op: 'set-value', node_id: 'regions', value: ['eu', 'us'] },
      { op: 'set-value', node_id: 'confirm', value: true },
      { op: 'set-value', node_id: 'replicas', value: 3 },
    ]);
    expect(view.seq).toBe(2);
    expect(input(view, 'name').value).toBe('sdk-api');
    expect(input(view, 'env').value).toBe('staging');
    expect(input(view, 'regions').value).toEqual(['eu', 'us']);
    expect(input(view, 'confirm').value).toBe(true);
    expect(input(view, 'replicas').value).toBe(3);
  });

  it('clears the value with null', () => {
    const view = patchWith(form(), 2, [{ op: 'set-value', node_id: 'name', value: null }]);
    expect(view.seq).toBe(2);
    expect('value' in input(view, 'name')).toBe(false);
  });

  it('leaves the view as it was for an unknown node, a non-input or a secret', () => {
    const start = form();
    const view = patchWith(start, 2, [
      { op: 'set-value', node_id: 'gone', value: 'x' },
      { op: 'set-value', node_id: 'note', value: 'x' },
      { op: 'set-value', node_id: 'token', value: 'hunter2' },
    ]);
    expect(view.seq).toBe(2);
    expect(view.nodes).toBe(start.nodes);
    expect('value' in input(view, 'token')).toBe(false);
  });

  it('refuses a value outside the input domain', () => {
    const start = form();
    const view = patchWith(start, 2, [
      { op: 'set-value', node_id: 'env', value: 'mars' },
      { op: 'set-value', node_id: 'confirm', value: 'yes' },
      { op: 'set-value', node_id: 'replicas', value: '3' },
      { op: 'set-value', node_id: 'regions', value: ['eu', 'moon'] },
      { op: 'set-value', node_id: 'name', value: 7 },
    ]);
    expect(view.nodes).toBe(start.nodes);
  });
});

it('LIVE_OPS names every patch op that view.json declares', () => {
  // A missing op is silently dropped while the seq still moves (set-value, V A4 b).
  const declared = viewSchema.$defs.live_op.oneOf.map(
    (branch: { properties: { op: { const: string } } }) => branch.properties.op.const,
  );
  expect([...LIVE_OPS].sort()).toEqual([...declared].sort());
});

it('reads the live node vocabulary from view.json, including containers and inputs', () => {
  expect(LIVE_NODE_TYPES).toEqual(viewSchema.$defs.component.oneOf.map((node) => node.properties.type.const));
});

it('keeps the generated live vocabulary in sync with view.json', () => {
  const { image_media, ...enums } = LIVE_VOCABULARY;
  expect(image_media).toEqual(viewSchema.$defs.picture.properties.media_type.enum);
  for (const key of Object.keys(enums) as (keyof typeof enums)[]) {
    expect(enums[key], key).toEqual(viewSchema.$defs[key].enum);
  }
});

describe('a timeline', () => {
  const T0 = 1767225600000;
  const lanes = [
    { id: 'build', label: 'Build', tone: 'ok', start: T0, end: T0 + 80_000 },
    { id: 'test', label: 'Run tests', tone: 'running', start: T0 + 20_000 },
  ];
  const board = (wire: unknown[] = lanes): LiveView => {
    const view = liveViewFromWire({
      id: 'ci',
      title: 'CI',
      seq: 0,
      nodes: [{ id: 'jobs', type: 'timeline', lanes: wire }],
    });
    if (!view) throw new Error('a timeline view must be paintable');
    return view;
  };
  const laneIds = (view: LiveView) => nodeOfType(view, 'jobs', 'timeline').lanes.map((lane) => lane.id);

  // A bar needs a place on the scale: no start, a fractional time, or an end before
  // the start would draw a bar the producer never meant.
  it('drops a lane that has no place on the scale', () => {
    expect(
      laneIds(
        board([
          ...lanes,
          { id: 'no-start', label: 'No start', tone: 'ok' },
          { id: 'fraction', label: 'Fraction', tone: 'ok', start: T0 + 0.5 },
          { id: 'backwards', label: 'Backwards', tone: 'ok', start: T0, end: T0 - 1 },
        ]),
      ),
    ).toEqual(['build', 'test']);
    expect(nodeOfType(board(), 'jobs', 'timeline').lanes[1]).not.toHaveProperty('end');
  });

  it('replaces the lanes on set, upserts them on append, and drops them on remove and clear', () => {
    const finished = { ...lanes[1], tone: 'ok', end: T0 + 90_000 };
    const late = { id: 'lint', label: 'Lint', tone: 'running', start: T0 + 30_000 };
    const appended = patched(board(), 1, [{ op: 'append', node_id: 'jobs', lanes: [late, finished] }]);
    expect(laneIds(appended)).toEqual(['build', 'test', 'lint']);
    expect(nodeOfType(appended, 'jobs', 'timeline').lanes[1]).toMatchObject({ tone: 'ok', end: T0 + 90_000 });
    expect(laneIds(patched(board(), 1, [{ op: 'set', node_id: 'jobs', lanes: [late] }]))).toEqual(['lint']);
    expect(laneIds(patched(board(), 1, [{ op: 'set', node_id: 'jobs', label: 'Jobs' }]))).toEqual(['build', 'test']);
    expect(laneIds(patched(board(), 1, [{ op: 'remove', node_id: 'jobs', item_ids: ['build'] }]))).toEqual(['test']);
    expect(laneIds(patched(board(), 1, [{ op: 'clear', node_id: 'jobs' }]))).toEqual([]);
  });

  it('puts every lane on one scale and runs a live lane to the clock', () => {
    const parsed = nodeOfType(board(), 'jobs', 'timeline').lanes;
    const geometry = timelineGeometry(parsed, T0 + 100_000);
    expect(geometry).toMatchObject({ total: 100_000, isRunning: true });
    expect(geometry.bars).toEqual([
      { id: 'build', left: 0, width: 0.8, duration: 80_000, isRunning: false },
      { id: 'test', left: 0.2, width: 0.8, duration: 80_000, isRunning: true },
    ]);
    expect(geometry.marks.map((mark) => mark.label)).toEqual(['0:00', '0:30', '1:00', '1:30']);
    expect(geometry.marks[1].left).toBe(0.3);
  });

  // A settled view draws to the time of its last end, so a receipt never moves; a
  // clock behind the producer gives a running lane no width rather than a negative one.
  it('holds a still picture at the last end and never draws a bar backwards', () => {
    const parsed = nodeOfType(board(), 'jobs', 'timeline').lanes;
    const still = timelineGeometry(parsed, timelineStill(parsed));
    expect(still.total).toBe(80_000);
    expect(still.bars[1]).toMatchObject({ left: 0.25, width: 0.75, duration: 60_000 });
    const behind = timelineGeometry([parsed[1]], T0);
    expect(behind).toMatchObject({ total: 0, marks: [] });
    expect(behind.bars[0]).toMatchObject({ width: 0, duration: 0 });
    expect(timelineGeometry([], T0)).toEqual({ total: 0, isRunning: false, bars: [], marks: [] });
  });
});


it('keeps each declared app icon through a snapshot and a node patch', () => {
  for (const icon of viewSchema.$defs.app_icon.enum) {
    const view = liveViewFromWire({ ...canonical.live, placement: 'attachment', icon });
    expect(view?.icon).toBe(icon);
    if (!view) throw new Error('the app must be readable');
    expect(applyLivePatch(view, {
      type: VIEW_PATCH_EVENT, kind: 'live', view_id: view.id,
      first_seq: 1, patch: canonical.patch,
    }).icon).toBe(icon);
  }
  expect(liveViewFromWire({ ...canonical.live, icon: 'future-icon' })?.icon)
    .toBe(viewSchema.$defs.app_icon.default);
});

// Verifier report: a saved reply of one no-break space came back as an empty
// attachment. The app contract does not count a no-break space as blank.
it('keeps a saved canvas draft of a no-break space as text', () => {
  const board = liveViewFromWire(primitives);
  if (!board) throw new Error('the fixture must be paintable');
  const draftOf = (draft: string) =>
    nodeOfType(
      patched(board, 1, [{ op: 'thread', node_id: 'canvas', thread: { id: 'late', item_id: 'verify', messages: [], draft } }]),
      'canvas',
      'canvas',
    ).threads.find((thread) => thread.id === 'late')?.draft;
  expect(draftOf('\u00a0')).toBe('\u00a0');
  expect(draftOf('\u001c')).toBeUndefined();
});

// Report: a person could not comment on an item of a board. A board now holds
// threads, and each thread lives and goes with its item.
it('keeps the threads of a board with their items through thread, remove and clear', () => {
  const board = liveViewFromWire(primitives);
  if (!board) throw new Error('the fixture must be paintable');
  const threads = (view: LiveView) => nodeOfType(view, 'canvas', 'canvas').threads.map((thread) => thread.id);
  expect(threads(board)).toEqual(['two-machines', 'contract-first']);
  const late = { id: 'late', item_id: 'verify', messages: [], draft: 'Check the phone.' };
  const added = patched(board, 1, [{ op: 'thread', node_id: 'canvas', thread: late }]);
  expect(threads(added)).toEqual(['two-machines', 'contract-first', 'late']);
  expect(nodeOfType(added, 'canvas', 'canvas').threads[2]).toMatchObject({ item_id: 'verify', draft: 'Check the phone.' });
  // A thread without an item has no place on a board.
  const lost = patched(added, 2, [{ op: 'thread', node_id: 'canvas', thread: { id: 'lost', messages: [], draft: 'x' } }]);
  expect(threads(lost)).toEqual(threads(added));
  // An id names a thread or an item. A removed item takes its threads with it.
  expect(threads(patched(added, 2, [{ op: 'remove', node_id: 'canvas', item_ids: ['late'] }]))).toEqual([
    'two-machines',
    'contract-first',
  ]);
  const cut = patched(added, 2, [{ op: 'remove', node_id: 'canvas', item_ids: ['tests'] }]);
  expect(threads(cut)).toEqual(['contract-first', 'late']);
  expect(nodeOfType(cut, 'canvas', 'canvas').cards.map((card) => card.id)).not.toContain('tests');
  expect(threads(patched(added, 2, [{ op: 'clear', node_id: 'canvas' }]))).toEqual([]);
});


it('keeps distinct canvas ids with spaces and their references through patches', () => {
  const canvas = primitives.nodes.find((node) => node.id === 'canvas')!;
  const spaced = '\u00a0a\u00a0';
  const spacedThread = '\u00a0note\u00a0';
  const board = liveViewFromWire({ ...primitives, nodes: [{
    ...canvas,
    focus: spaced,
    is_selectable: true,
    selected_ids: [spaced],
    cards: [
      { id: 'a', title: 'First frame', kind: 'frame' },
      { id: spaced, title: 'Second frame', kind: 'frame' },
      { id: 'child', title: 'Child', parent: spaced, edges: [{ from: spaced }] },
    ],
    threads: [{ id: 'note', item_id: 'a', messages: [], draft: 'Check it.' }],
  }] })!;
  const node = (view: LiveView) => nodeOfType(view, 'canvas', 'canvas');
  expect(node(board)).toMatchObject({
    focus: spaced,
    selected_ids: [spaced],
    cards: [{ id: 'a' }, { id: spaced }, { id: 'child', parent: spaced, edges: [{ from: spaced }] }],
  });
  const changed = patched(board, 1, [
    { op: 'append', node_id: 'canvas', cards: [{ id: spaced, title: 'Changed', kind: 'frame' }] },
    { op: 'set', node_id: 'canvas', focus: spaced, selected_ids: ['a', spaced] },
    { op: 'thread', node_id: 'canvas', thread: { id: spacedThread, item_id: spaced, messages: [], draft: 'Check it.' } },
  ]);
  expect(node(changed)).toMatchObject({
    focus: spaced,
    selected_ids: ['a', spaced],
    cards: [{ id: 'a', title: 'First frame' }, { id: spaced, title: 'Changed' }, { id: 'child' }],
    threads: [{ id: 'note', item_id: 'a' }, { id: spacedThread, item_id: spaced }],
  });
  expect(node(patched(changed, 2, [{ op: 'remove', node_id: 'canvas', item_ids: [spacedThread] }])).threads)
    .toMatchObject([{ id: 'note', item_id: 'a' }]);
  expect(node(patched(changed, 2, [{ op: 'remove', node_id: 'canvas', item_ids: [spaced] }]))).toMatchObject({
    selected_ids: ['a'],
    cards: [{ id: 'a' }, { id: 'child' }],
    threads: [{ id: 'note', item_id: 'a' }],
  });
});
