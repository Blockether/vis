import { createHash } from 'node:crypto';
import { expect, test } from 'vitest';
import { replayPage, snapshot, turnDetail } from './replay-capture.mjs';

const query = (s) => new URLSearchParams(s);
const steps = [{ id: 'one' }, { id: 'two' }, { id: 'three' }];
const row = { turn_id: 'turn', iterations: steps };
const revision = createHash('sha256').update('["one","two","three"]').digest('hex');

test('matches the compact tail and recovers its omitted trace prefix', () => {
  const page = replayPage([row], query('limit=5&iteration_limit=1'));
  expect(page).toEqual({ turns: [{ ...row, iterations: steps.slice(2), iterations_offset: 2,
    iterations_total: 3, trace_revision: revision }], offset: 0, total: 1, has_more: false });
  const detail = { row: { turn_id: row.turn_id }, trace: { iterations: steps } };
  expect(turnDetail(detail, query('include=trace&before=2&trace_revision=' + revision))).toEqual({
    ...detail.row, trace: { iterations: steps.slice(0, 2), prefix_revision: revision },
  });
  expect(turnDetail(detail, query('include=trace&before=2&trace_revision=stale'))).toEqual({
    ...detail.row, trace: { iterations: steps, trace_revision: revision },
  });
});

test('reads an unlimited page whole and caps a limited page from the tail', () => {
  const turns = [0, 1, 2].map((turn_id) => ({ turn_id, iterations: [], request: 'x'.repeat(800_000) }));
  expect(replayPage(turns, query('')).turns).toEqual(turns);
  expect(replayPage(turns, query('limit=3'))).toEqual({ turns: turns.slice(1), offset: 1, total: 3, has_more: true });
  expect(replayPage(turns, query('offset=9&limit=1'))).toEqual({ turns: [], offset: 3, total: 3, has_more: true });
});

test('wraps protocol-24 reads with the selected protocol-25 snapshot sections', () => {
  const capture = { session: { root: '/fixture' }, turns: [row], queue: { turns: [], queue_paused: null },
    liveViews: { views: [] }, inputViews: { requests: [] } };
  expect(snapshot(capture, query(''), 'epoch')).toEqual(capture.session);
  expect(snapshot(capture, query('include=resume,queued,transcript,live_views,input_views'), 'epoch')).toEqual({
    root: '/fixture', attach: { cursor: 0, epoch: 'epoch' }, queued_turns: [], queue_paused: null,
    resume: { root: '/fixture', cursor: 0, queued_turns: [], queue_paused: null, running_client_id: null },
    transcript: { turns: [row], offset: 0, total: 1, has_more: false },
    live_views: { views: [] }, input_views: { requests: [] },
  });
});

test('keeps the archived session out of the default list without losing it', async () => {
  const { replayArchiveMatches } = await import('./replay-capture.mjs');
  const archived = { archived_at: '2026-01-01T00:00:00Z' };
  expect(replayArchiveMatches(archived, null)).toBe(false);
  expect(replayArchiveMatches(archived, 'only')).toBe(true);
  expect(replayArchiveMatches(archived, 'include')).toBe(true);
  expect(replayArchiveMatches({ archived_at: null }, 'only')).toBe(false);
});
