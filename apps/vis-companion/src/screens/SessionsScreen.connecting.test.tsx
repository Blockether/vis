// @vitest-environment jsdom
import { act, screen, within } from '@testing-library/react';
import { afterEach, expect, describe, it, vi } from 'vitest';

import { GatewayClient } from '../lib/gateway';
import { rememberMachineOutage } from '../lib/fleet-outage';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';
import type { FleetRequest } from './sessions-screen-harness';

let restore = () => {};
afterEach(() => restore());

/** Let every poll, probe and repaint that fits inside `ms` happen. */
const settle = async (ms = 0) => {
  await act(async () => {
    await vi.advanceTimersByTimeAsync(ms);
  });
};

/** The fleet window this list owns: the `/v1/sessions` read WITHOUT a `root=`. */
const windowReads = (requests: FleetRequest[]) =>
  requests.filter(
    (request) => request.path.startsWith('/v1/sessions?') && !request.path.includes('root='),
  ).length;

/** One project's own page of its own history — the read a prefetch multiplies. */
const projectReads = (requests: FleetRequest[]) =>
  requests.filter(
    (request) => request.path.startsWith('/v1/sessions?') && request.path.includes('root='),
  ).length;

/** The wall of bands inside a project, which no fleet frame announces. */
const groupReads = (requests: FleetRequest[]) =>
  requests.filter((request) => request.path.startsWith('/v1/session-groups')).length;

/** The machine switch over the list: the only place a machine's own state is spoken. */
const strip = () => within(screen.getByLabelText('Machines'));

const row = (id: string, title: string) =>
  listSession({ id, title, root: '/w/one' });

// Regression, user report (paraphrased: the phone shows a machine as broken the moment the
// app opens, then shows a finished-looking list of old rows, and keeps refreshing). Three
// separate claims the screen made before the gateway had said anything in this run.
describe('session list during the first read', () => {
  it('keeps the machine visible without a connection message during a retry', async () => {
    const conns = [{ url: 'http://connecting-tower.example.com', token: 't', label: 'tower' }];
    // What the run before this one wrote down; it is kept for up to thirty days.
    rememberMachineOutage(conns[0].url, 'Failed to fetch');

    const view = renderSessionsScreen({
      machines: [{ label: 'tower', holdsList: true }],
      at: conns,
    });
    restore = view.restore;

    expect(strip().getByText('tower')).toBeVisible();
    expect(strip().queryByText('Connecting…')).toBeNull();
    expect(strip().queryByRole('button', { name: /^Reconnect to tower/ })).toBeNull();
  });

  it('shows cached rows without a loading footer until the machine answers', async () => {
    const beta = { label: 'beta', sessions: [row('b1', 'Second')] };
    const first = renderSessionsScreen({ machines: [beta] });
    restore = first.restore;
    expect(await screen.findByText('Second')).toBeVisible();
    first.unmount();

    // The relaunch: the saved window is seeded in the first frame, and this gateway is
    // slow to speak.
    const again = renderSessionsScreen({
      machines: [{ ...beta, sessions: [row('b1', 'Updated')], holdsList: true }],
      at: first.conns,
    });
    restore = () => {
      again.restore();
      first.restore();
    };
    // The saved rows still paint in this very frame, which is why they are saved.
    expect(new GatewayClient(first.conns[0]).cachedSessions()).toHaveLength(1);
    expect(screen.getByText('Second')).toBeVisible();
    expect(screen.queryByText('Reading sessions...')).toBeNull();
    expect(strip().queryByText('Connecting…')).toBeNull();

    again.releasePages();
    expect(await screen.findByText('Updated')).toBeVisible();
  });

  it('keeps cached rows visible during a remembered outage', async () => {
    const beta = { label: 'beta', sessions: [row('b1', 'Second')] };
    const first = renderSessionsScreen({ machines: [beta] });
    restore = first.restore;
    expect(await screen.findByText('Second')).toBeVisible();
    first.unmount();
    // What the run before this one wrote down, over rows this device also saved.
    rememberMachineOutage(first.conns[0].url, 'Failed to fetch');

    const again = renderSessionsScreen({
      machines: [{ ...beta, sessions: [row('b1', 'Updated')], holdsList: true }],
      at: first.conns,
    });
    restore = () => {
      again.restore();
      first.restore();
    };
    expect(screen.getByText('Second')).toBeVisible();
    expect(screen.queryByText('Reading sessions...')).toBeNull();
    expect(strip().queryByText('Connecting…')).toBeNull();

    again.releasePages();
    expect(await screen.findByText('Updated')).toBeVisible();
  });

  it('does not declare a machine empty while its reconnect read is in flight', async () => {
    const conns = [{ url: 'http://empty-tower.example.com', token: 't', label: 'tower' }];
    rememberMachineOutage(conns[0].url, 'Failed to fetch');

    const view = renderSessionsScreen({
      machines: [{ label: 'tower', holdsList: true }],
      at: conns,
    });
    restore = view.restore;

    expect(screen.getByRole('status', { name: 'Loading sessions' })).toBeVisible();
    expect(screen.queryByText('No projects yet')).toBeNull();
    expect(screen.queryByText('Reading sessions...')).toBeNull();
    expect(strip().queryByText('Connecting…')).toBeNull();
  });

  // The other half of it: an empty answer is still an answer, so nothing may claim a wait
  // over one. A machine confirmed dark in this run has answered the only way it can too, and
  // its tile carries the retry rather than `Connecting…` (`SessionsScreen.fleet.test`).
  it('declares a machine empty once it has answered that way', async () => {
    const view = renderSessionsScreen({ machines: [{ label: 'tower', sessions: [] }] });
    restore = view.restore;

    expect(await screen.findByText('No projects yet')).toBeVisible();
    expect(screen.queryByText('Reading sessions...')).toBeNull();
    expect(screen.queryByRole('status', { name: 'Loading sessions' })).toBeNull();
  });

  // Regression, same report: cb30d0f39 revalidated every project window on every
  // ACCEPTED snapshot, including the idle polls whose answer is the rows already on
  // screen — so a phone paid a full project prefetch every five seconds to learn
  // nothing. The wall of bands still revalidates, because nothing else announces it.
  it('does not re-read a project window for a poll that is not news', async () => {
    vi.useFakeTimers();
    const view = renderSessionsScreen({
      machines: [{ label: 'alpha', sessions: [row('a1', 'First')] }],
    });
    restore = () => {
      vi.useRealTimers();
      view.restore();
    };
    await settle(200);
    expect(screen.getByText('First')).toBeVisible();
    const windows = windowReads(view.requests);
    const pages = projectReads(view.requests);
    const walls = groupReads(view.requests);
    expect(pages).toBeGreaterThan(0);

    // Thirty seconds of the safety-net poll, every tick answering with the list on screen.
    await settle(30_000);
    expect(windowReads(view.requests)).toBeGreaterThan(windows);
    expect(projectReads(view.requests)).toBe(pages);
    expect(groupReads(view.requests)).toBeGreaterThan(walls);
  });
});
