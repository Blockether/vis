import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { readFile } from 'node:fs/promises';
import { join } from 'node:path';

const uuid = /^[\da-f]{8}(?:-[\da-f]{4}){3}-[\da-f]{12}$/i;
const revision = (steps) => createHash('sha256').update(JSON.stringify(steps.map(({ id }) => id))).digest('hex');
const bytes = (value) => Buffer.byteLength(JSON.stringify(value));

export async function loadCapture(directory) {
  const read = async (name) => JSON.parse(await readFile(join(directory, `${name}.json`), 'utf8'));
  const [session, transcript, forks, queue, vc, model, slashes, keybindings, liveViews, inputViews] = await Promise.all(
    ['session', 'transcript', 'forks', 'queue', 'vc', 'model', 'slashes', 'keybindings', 'views-live', 'views-input'].map(read),
  );
  // The replay has no live turn, event history or owner. Do not silently drop one.
  assert(uuid.test(session.id) && session.status === 'idle' && !session.live && session.current_turn_id === null,
    'Replay requires one idle session');
  assert.equal(transcript.offset, 0, 'Replay requires a transcript starting at offset 0');
  assert.equal(transcript.total, transcript.turns.length, 'Replay requires every transcript row');
  const details = new Map(await Promise.all(transcript.turns.map(async ({ turn_id, iterations }) => {
    assert(uuid.test(turn_id), 'Invalid turn ID in capture');
    const [row, trace] = await Promise.all([read(`trace-${turn_id}`), read(`steps-${turn_id}`)]);
    assert(row.session_id === session.id && row.turn_id === turn_id, 'Turn detail does not match the capture');
    assert.deepEqual(trace.iterations.map(({ id }) => id), iterations.map(({ id }) => id),
      'Separate trace and transcript must have the same complete iteration IDs');
    return [turn_id, { row, trace }];
  })));
  assert.equal(details.size, transcript.total, 'Duplicate turn in capture');
  return { session, turns: transcript.turns, details, forks, queue, vc, model, slashes, keybindings, liveViews, inputViews };
}

// Match transcript_window/transcript_page and keep_steps in vis-core: count
// from the tail, then keep the newest rows that fit the byte budget.
export function replayPage(turns, query, defaultLimit = null) {
  const requestedLimit = query.get('limit') ?? defaultLimit;
  const limited = requestedLimit != null;
  const limit = limited ? Math.max(0, Number(requestedLimit)) : turns.length;
  const start = Math.min(turns.length, Math.max(0, Number(query.get('offset') ?? (turns.length - limit))));
  const stepLimit = Number(query.get('iteration_limit'));
  const compact = stepLimit > 0;
  let pageBytes = 0;
  const rows = [];
  for (const row of turns.slice(start, start + limit).reverse()) {
    const steps = row.iterations;
    let next = row;
    if (compact) {
      let stepBytes = 0;
      const kept = [];
      for (const step of steps.slice(-stepLimit).reverse()) {
        stepBytes += bytes(step);
        if (stepBytes > 128 * 1024) break;
        kept.unshift(step);
      }
      const offset = steps.length - kept.length;
      next = { ...row, iterations: kept, iterations_offset: offset, iterations_total: steps.length,
        ...(offset ? { trace_revision: revision(steps) } : {}) };
    }
    pageBytes += bytes(next) + 1;
    if (limited && pageBytes > (compact ? 256 : 2048) * 1024 && rows.length) break;
    rows.unshift(next);
  }
  const offset = Math.min(start + limit, turns.length) - rows.length;
  return { turns: rows, offset, total: turns.length, has_more: offset > 0 };
}

export function snapshot(capture, query, epoch) {
  const include = new Set(query.get('include')?.split(',').map((section) => section.trim()) ?? []);
  const { session, queue, turns, liveViews, inputViews, model, slashes, keybindings } = capture;
  const result = { ...session };
  if (include.size) result.attach = { epoch, cursor: 0 };
  const queued = { queued_turns: queue.turns, queue_paused: queue.queue_paused };
  if (include.has('queued')) Object.assign(result, queued);
  if (include.has('resume')) result.resume = { root: session.root, cursor: 0, ...queued, running_client_id: null };
  if (include.has('transcript')) result.transcript = replayPage(turns, query, 20);
  if (include.has('live_views')) result.live_views = liveViews;
  if (include.has('input_views')) result.input_views = inputViews;
  if (include.has('model')) result.model_settings = model;
  if (include.has('slashes')) result.slashes = slashes;
  if (include.has('keybindings')) result.keybindings = keybindings;
  return result;
}

export function turnDetail({ row, trace }, query) {
  if (query.get('include') !== 'trace') return row;
  if (!query.has('trace_revision')) return { ...row, trace };
  const steps = trace.iterations;
  const current = revision(steps);
  const count = Number(query.get('before'));
  if (query.get('trace_revision') === current && Number.isInteger(count) && count > 0 && count <= steps.length) {
    return { ...row, trace: { iterations: steps.slice(0, count), prefix_revision: current } };
  }
  return { ...row, trace: { ...trace, trace_revision: current } };
}

export function replayArchiveMatches(session, filter) {
  const archived = session.archived_at != null;
  return filter === 'include' || archived === (filter === 'only');
}
