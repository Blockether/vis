// Mounting the WHOLE app, so the shell's own tests can look at the chrome.
//
// `App` reads its paired machines out of the mirrored web storage on the first
// frame (`loadConnectionsSync`), and everything after that is `fetch` against
// those gateways — so seeding one key and holding that one seam is the whole
// setup. Each mount gets a fresh gateway ORIGIN: the gateway client cache and
// its snapshots are keyed by URL, and a reused one lets a previous test's rows
// paint the next test's first frame — so a test that is ABOUT addresses (the
// durability order lives in `lib/endpoints`, which reads the HOST) names its
// own `url`/`alts` and owns the reuse it takes on.
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { act, render, waitFor } from '@testing-library/react';

// Resolve the lazy graph before measuring shell interactions, not Vite transforms.
// The prefetch regression deliberately rejects this chunk; keep that rejection
// cached so App still exercises its own failed-prefetch handling.
await import('@/scenes/Session/SessionScreen').catch(() => {});
await import('@/scenes/Settings/SettingsScreen').catch(() => {});
import { App } from './App';
import type { WebLaunch } from './lib/web-launch';
import { answerTo, gatewayCall, type Answers, type GatewayCall } from './test-gateway';
import { pushStatus } from './test-wire';
import { attached } from './lib/attach-test-fixture';
import { APP_MIN_GATEWAY_PROTOCOL, APP_PROTOCOL } from './lib/compat';
import { searchAnswer, sessionsWindow } from '@/scenes/Sessions/sessions-screen-harness';
import type { AttachRequest, Session } from './lib/wire.generated';
import type { GatewayConn } from './lib/types';

export interface AppMachine {
  requireFirstToken?: boolean;
  label?: string;
  sessions?: Session[];
  /** Answers by route name. A function that returns undefined leaves the usual answer. */
  routes?: Answers;
  /** The saved address, when the test needs a real LAN/tailnet shape. */
  url?: string;
  /** Every other address the SAME gateway answers on, as the app saved them. */
  alts?: string[];
  /** This device was told to use `url` BY NAME. */
  pinned?: boolean;
}

let origins = 0;

/**
 * Wait until the session that just opened on a phone has slid in. Until then the
 * list is still on the glass behind it, and the transcript takes no stroke.
 */
export async function sessionArrived(): Promise<void> {
  await waitFor(
    () => {
      const pane = document.querySelector('main')?.lastElementChild;
      if (!(pane instanceof HTMLElement) || pane.style.transform) throw new Error('still sliding in');
    },
    { timeout: 2000 },
  );
  // The list learns that it is hidden in a background render, after that frame.
  await act(() => new Promise<void>((done) => setTimeout(done, 20)));
}

export function renderApp({
  machines = [{}] as AppMachine[],
  onInvite = undefined as import('@/scenes/Machines/Machines').ReviewInvitation | undefined,
  /** False for a first import: gateways answer, but this device has no pairing yet. */
  initiallyPaired = true,
  /** Addresses that answer nothing at all — a LAN address from another network. */
  unreachable = [] as string[],
  /** The machine saved as both primary and current, by fixture index. */
  primary = 0,
  /** Durable order returned by the primary, by fixture index. */
  machineOrder = null as number[] | null,
  /** A `vis-agent web` launch the app read from its address before the first render. */
  launch = null as WebLaunch | null,
} = {}) {
  const conns: GatewayConn[] = machines.map((machine, index) => {
    const id = `app-gateway-${++origins}`;
    return {
      url: machine.url ?? `http://${id}.example.com`,
      token: machine.requireFirstToken ? undefined : 't',
      id,
      label: machine.label ?? `machine-${index + 1}`,
      ...(machine.alts ? { alts: machine.alts } : {}),
      ...(machine.pinned ? { pinned: true } : {}),
    };
  });
  // Every address of a machine answers AS that machine: one gateway on the LAN
  // and on the tailnet is one row, not two.
  const byOrigin = new Map<string, { machine: AppMachine; conn: GatewayConn }>();
  conns.forEach((conn, index) => {
    for (const address of [conn.url, ...(conn.alts ?? [])])
      byOrigin.set(new URL(address).origin, { machine: machines[index]!, conn });
  });
  const dead = new Set(unreachable.map((address) => new URL(address).origin));
  // Both mirrors: the sync read is plain web storage, the async one comes back
  // through Capacitor Preferences, whose web implementation prefixes its keys.
  const primaryConn = initiallyPaired ? (conns[primary] ?? conns[0]) : undefined;
  for (const prefix of ['', 'CapacitorStorage.']) {
    localStorage.setItem(`${prefix}vis.connections`, JSON.stringify(initiallyPaired ? conns : []));
    localStorage.setItem(`${prefix}vis.primaryConnection`, primaryConn?.url ?? '');
  }

  const answer = (body: unknown) =>
    body instanceof Response ? body : new Response(JSON.stringify(body), {
      status: 200,
      headers: { 'Content-Type': 'application/json', ETag: `"${origins}"` },
    });

  /** Every request the fakes answered, newest last. */
  const requests: GatewayCall[] = [];
  const previousFetch = globalThis.fetch;
  let streamNumber = 0;
  const streams = new Map<string, (event: object) => void>();
  globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
    const call = gatewayCall(input, init);
    const { origin, query, route } = call;
    requests.push(call);
    // An address that answers NOTHING fails the way a dead LAN address does:
    // a network error, never a status, so failover has to see it as one.
    if (dead.has(origin)) throw new TypeError('Failed to fetch');
    const entry = byOrigin.get(origin);
    if (!entry) return answer({});
    const machine = entry.machine;
    if (machine.requireFirstToken && route !== 'health' && route !== 'identitySigner' && !call.headers.get('authorization')) {
      return Response.json({ error: { type: 'unauthorized', message: 'Token required' } }, { status: 401 });
    }
    const sections = new Set(query.include?.split(','));
    const row = machine.sessions?.find((session) => session.id === call.params.sid);
    const given = route && machine.routes?.[route] !== undefined ? await answerTo(machine.routes, call) : undefined;
    if (route === 'session' && sections.size) {
      return answer({
        ...row,
        attach: { epoch: 'epoch-1', cursor: 0 },
        ...(sections.has('queued') && { queued_turns: [], queue_paused: null }),
        ...(sections.has('transcript') && { transcript: { turns: [], offset: 0, total: 0 } }),
        ...(sections.has('live_views') && { live_views: { views: [] } }),
        ...(sections.has('input_views') && { input_views: { requests: [] } }),
        ...(sections.has('model') && { model_settings: { model: row?.model_pref ?? null, default: null } }),
        ...(sections.has('slashes') && { slashes: { commands: [] } }),
        ...(given as object | undefined),
      });
    }
    if (given !== undefined) return answer(given);
    if (route === 'sessionAppLaunchers') return answer({ apps: [] });
    if (route === 'router') return answer({ providers: [] });
    if (route === 'devices') return answer({ devices: [], push: pushStatus() });
    if (route === 'streamAttach') {
      const id = `test-stream-${++streamNumber}`;
      const body = new ReadableStream<Uint8Array>({
        start(controller) {
          const send = (event: object) => controller.enqueue(new TextEncoder().encode(`data: ${JSON.stringify(event)}\n\n`));
          streams.set(id, send);
          send({ type: 'stream.ready', stream_id: id, epoch: 'epoch-1', max_sessions: 32 });
        },
        cancel() { streams.delete(id); },
      });
      return { ok: true, status: 200, body } as unknown as Response;
    }
    if (route === 'updateAttach') {
      const send = streams.get(call.params.stream_id!);
      if (!send) return new Response(null, { status: 404 });
      const control = call.body as Partial<Required<AttachRequest>> | null;
      if (!Array.isArray(control?.attach) || !Array.isArray(control.detach)) return new Response(null, { status: 400 });
      const { attach, detach } = control;
      for (const { session_id, attach_id } of attach) send(attached(session_id, { attach_id }));
      return answer({ attached: attach, detached: detach, missing: [] });
    }
    if (route === 'session') return answer(row ?? {});
    if (route === 'machineOrder')
      return answer({
        machine_ids: (
          machineOrder ?? [
            primary,
            ...conns.map((_, index) => index).filter((index) => index !== primary),
          ]
        ).map((index) => conns[index]!.id),
      });
    if (route === 'listSessions') return answer(sessionsWindow(machine.sessions ?? [], query));
    if (route === 'searchSessions')
      return answer(searchAnswer(machine.sessions ?? [], query));
    // The handshake every screen waits on: a gateway speaking this build's wire.
    const protocol = {
      protocol: APP_PROTOCOL,
      min_client: APP_PROTOCOL,
      min_gateway: APP_MIN_GATEWAY_PROTOCOL,
      version: '0.0.0-test',
    };
    if (route === 'health')
      return answer({
        status: 'ok',
        id: entry.conn.id,
        protocol,
      });
    // A capabilities answer a session screen can actually mount against: it
    // reads `features` on its first frame, so a gateway without one is not a
    // gateway this app runs on.
    if (route === 'capabilities')
      return answer({
        version: 1,
        addresses: [entry.conn.url, ...(entry.conn.alts ?? [])],
        protocol,
        compatibility: { is_compatible: true },
        features: {
          chat: { enabled: true },
          attachments: {
            enabled: true,
            transport: 'inline-base64',
            media_types: ['image/png'],
            max_files: 4,
            max_file_bytes: 1_000_000,
            max_video_bytes: 1_000_000,
            max_audio_bytes: 1_000_000,
          },
          voice: {
            enabled: false,
            transport: 'audio/wav',
            transcription: 'gateway-local',
            model: { state: 'absent' },
          },
        },
      });
    return answer({});
  }) as typeof fetch;

  const view = render(<App launch={launch} onInvite={onInvite} />);

  return {
    ...view,
    conns,
    requests,
    /** Put the real `fetch` and an empty pairing back; every mount must call it. */
    restore() {
      globalThis.fetch = previousFetch;
      localStorage.clear();
    },
  };
}
