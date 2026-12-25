// @vitest-environment jsdom
import { act, cleanup, render, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { gatewayCall } from '../../test-gateway';

import { GatewayClient, SESSION_CACHE_LIMIT } from '../../lib/gateway';
import type { Session } from '../../lib/wire.generated';
import { MachineSpaces, ProjectGroup } from './SessionProjectGroups';
import { sessionRow } from '../../test-wire';

const ROOT = '/project';
const GROUP = 'ready-space';
const conn = { url: 'http://gateway.example.com' };
const turns = [{
  turn_id: 'answer', request: 'A question', status: 'completed', steps: [], revisions: [],
  content: [{ id: 'prose', type: 'prose', markdown: 'The spaceSessions answer is ready.' }],
}];

class RowObserver {
  static instances: RowObserver[] = [];
  targets = new Set<Element>();
  readonly callback: IntersectionObserverCallback;
  constructor(callback: IntersectionObserverCallback) {
    this.callback = callback;
    RowObserver.instances.push(this);
  }
  observe = (target: Element) => { this.targets.add(target); };
  unobserve = (target: Element) => { this.targets.delete(target); };
  disconnect = vi.fn(() => { this.targets.clear(); });
}

function nearRow(id: string, isIntersecting: boolean) {
  act(() => {
    for (const observer of RowObserver.instances) {
      const entries = [...observer.targets]
        .filter((target) => target.getAttribute('data-session-row') === id)
        .map((target) => ({ target, isIntersecting }) as IntersectionObserverEntry);
      if (entries.length) observer.callback(entries, observer as unknown as IntersectionObserver);
    }
  });
}

beforeEach(() => {
  localStorage.clear();
  RowObserver.instances = [];
  vi.stubGlobal('IntersectionObserver', RowObserver);
});

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

async function project(name: string) {
  const client = new GatewayClient({ url: `${conn.url}/${name}` });
  const row = (id: string, space: string | null): Session => sessionRow({
    id, title: id, live: false, turn_count: 1, answer_count: 1,
    is_unread: true, unread_answers: 1, modified_at: 1, space_ids: space === null ? [] : [space],
    root: ROOT,
  });
  const loose = Array.from({ length: SESSION_CACHE_LIMIT }, (_, i) => row(`loose-${i}`, null));
  const spaceSessions = Array.from({ length: 14 }, (_, i) => row(`grouped-${i}`, GROUP));
  const bodies: string[] = [];
  vi.stubGlobal('fetch', vi.fn(async (input: string) => {
    const { route, params } = gatewayCall(input);
    if (route === 'transcript') {
      bodies.push(params.sid!);
      return new Response(JSON.stringify({ turns, total: 1, offset: 0, has_more: false }));
    }
    if (route === 'listSpaces') return new Response(JSON.stringify({
      spaces: [{ id: GROUP, name: 'Ready group', color: 'blue', position: 0, session_count: spaceSessions.length }],
      total: 1, session_total: spaceSessions.length, offset: 0, limit: null, has_more: false,
    }));
    return new Response(JSON.stringify({ sessions: loose, space_sessions: spaceSessions, total: loose.length }));
  }));
  const view = render(
    <>
    <MachineSpaces
      projects={[{ root: ROOT, label: 'Project', projectId: 'project', sessions: [],
        tally: { count: 24, live: 0, awaiting: 0, unread: 24 } }]}
      machine={{ conn, sessions: [] }}
      context={{ getClient: () => client, drafts: {}, needle: '', openRow: null,
        previewId: null, preview: null, actions: {
          commands: { open: vi.fn(), rename: vi.fn(async () => {}), requestDelete: vi.fn(), toggleStar: vi.fn() },
          deletion: { target: null, isBusy: false, error: null, confirm: vi.fn(), cancel: vi.fn() },
        } }}
      reading={{ pageSize: 10, isVisible: true }}
      creation={{ state: null, start: vi.fn(async () => {}), importSnapshot: vi.fn() }}
    />
    <ProjectGroup
      group={{ root: ROOT, label: 'Project', projectId: 'project', sessions: [],
        tally: { count: 24, live: 0, awaiting: 0, unread: 24 } }}
      machine={{ conn, sessions: [] }}
      context={{ getClient: () => client, drafts: {}, needle: '', openRow: null,
        previewId: null, preview: null, actions: {
          commands: { open: vi.fn(), rename: vi.fn(async () => {}), requestDelete: vi.fn(), toggleStar: vi.fn() },
          deletion: { target: null, isBusy: false, error: null, confirm: vi.fn(), cancel: vi.fn() },
        } }}
      reading={{ pageSize: 10, isVisible: true }}
      creation={{ state: null, start: vi.fn(async () => {}), importSnapshot: vi.fn() }}
      initiallyOpen
    />
    </>,
  );
  await screen.findByRole('button', { name: 'Space Ready group' });
  await waitFor(() => expect(client.cachedTranscript(loose[9].id)).toEqual(turns));
  const poll = () => client.listProjectPage(ROOT, 10, '', new Map(), undefined, true, 'exclude', undefined, true);
  return { client, loose, spaceSessions, bodies, poll, ...view };
}

// Regression: loose NEW rows used the cache budget; scrolling a Space did not warm its rows.
describe('NEW answers inside session groups', () => {
  it('warms visible and scrolled rows beyond the initial ten without a press', async () => {
    const { client, spaceSessions, bodies } = await project('space-scroll');
    expect(client.cachedTranscript(spaceSessions[0].id)).toBeNull();
    nearRow(spaceSessions[0].id, true);
    await waitFor(() => expect(client.cachedTranscript(spaceSessions[0].id)).toEqual(turns));
    expect(client.cachedTranscript(spaceSessions[13].id)).toBeNull();

    nearRow(spaceSessions[0].id, false);
    nearRow(spaceSessions[13].id, true);
    await waitFor(() => expect(client.cachedTranscript(spaceSessions[13].id)).toEqual(turns));
    await expect(client.transcriptIfMoved(spaceSessions[13].id, spaceSessions[13])).resolves.toBeNull();
    expect(bodies.filter((sid) => sid === spaceSessions[13].id)).toHaveLength(1);
    const rowObservers = RowObserver.instances.filter((observer) =>
      [...observer.targets].some((target) => target.hasAttribute('data-session-row')),
    );
    expect(rowObservers).toHaveLength(1);
  });

  it('keeps visible answers through list polls and releases them when they leave the viewport', async () => {
    const { client, spaceSessions, loose, bodies, poll, unmount } = await project('space-retain');
    nearRow(spaceSessions[13].id, true);
    await waitFor(() => expect(client.cachedTranscript(spaceSessions[13].id)).toEqual(turns));
    await act(async () => { await poll(); await poll(); });
    expect(client.cachedTranscript(spaceSessions[13].id)).toEqual(turns);
    expect(bodies.filter((sid) => sid === spaceSessions[13].id)).toHaveLength(1);
    expect([...loose, ...spaceSessions].filter((row) => client.cachedTranscript(row.id))).toHaveLength(SESSION_CACHE_LIMIT);

    nearRow(spaceSessions[13].id, false);
    await act(async () => { await poll(); });
    expect(client.cachedTranscript(spaceSessions[13].id)).toBeNull();
    unmount();
    expect(RowObserver.instances.every((observer) => observer.targets.size === 0)).toBe(true);
    expect(RowObserver.instances.every((observer) => observer.disconnect.mock.calls.length > 0)).toBe(true);
  });
});
