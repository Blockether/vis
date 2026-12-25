// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from 'vitest';
import { gatewayCall } from '../test-gateway';

type Host = (command: string) => Promise<unknown>;
type DesktopWindow = Window & { __TAURI__?: unknown };

/** This computer as the desktop host and the loopback gateway report it. */
function computer(start: {
  isInstalled: boolean;
  installs: boolean;
  /** The gateway serves only a request with this token. */
  token?: string;
  /** The token that the host reads on this computer. */
  saved?: string;
  /** The commit of the installed dev build. */
  build?: string;
  /** The newest build that a check finds. */
  newest?: { track: string; build: string };
  /** The gateway process ends at once and writes this log. */
  gatewayFails?: string[];
}) {
  const world = { isInstalled: start.isInstalled, isUp: false, calls: [] as string[] };
  vi.stubGlobal('fetch', async (input: RequestInfo | URL, init?: RequestInit) => {
    if (!world.isUp) throw new TypeError('connection refused');
    // The health route answers each client, also one that the gateway refuses.
    if (gatewayCall(input, init).route === 'health') {
      return Response.json({ id: 'gw-local', require_token: Boolean(start.token) });
    }
    const sent = new Headers(init?.headers).get('Authorization');
    return start.token && sent !== `Bearer ${start.token}`
      ? new Response('{}', { status: 401 })
      : Response.json({});
  });
  const host: Host = async (command) => {
    world.calls.push(command);
    if (command === 'engine_run') world.isInstalled = start.installs;
    if (command === 'engine_gateway_token') return start.saved ?? null;
    if (command === 'engine_gateway_start') world.isUp = !start.gatewayFails;
    if (command === 'engine_gateway_running') return !start.gatewayFails;
    if (command === 'engine_gateway_log') return start.gatewayFails ?? [];
    if (command === 'engine_progress') {
      return { task: 'install', running: false, ok: world.isInstalled, log: ['HTTP 503'] };
    }
    if (command === 'engine_status') {
      const version = world.isInstalled ? '0.5.21' : null;
      const build = start.build ?? null;
      return { supported: true, installed: world.isInstalled, version, track: 'dev', build };
    }
    if (command === 'engine_latest') return start.newest ?? null;
    return null;
  };
  (window as DesktopWindow).__TAURI__ = { core: { invoke: host } };
  return world;
}

async function bootedEngine() {
  vi.resetModules();
  const engine = await import('./local-engine');
  await engine.bootLocalEngine();
  return engine;
}

afterEach(() => {
  delete (window as DesktopWindow).__TAURI__;
  vi.unstubAllGlobals();
});

describe('Vis on this computer', () => {
  it('installs the engine on request, starts its gateway and asks the app to pair', async () => {
    const world = computer({ isInstalled: false, installs: true });
    const engine = await bootedEngine();
    expect(engine.localEngineState().engine).toEqual({ kind: 'absent' });
    expect(world.calls).not.toContain('engine_run');

    await engine.installEngine();

    expect(engine.localEngineState()).toMatchObject({
      engine: { kind: 'running', version: '0.5.21' },
      isGatewayOpen: true,
      wantsPairing: true,
    });
  });

  it('keeps the log of a failed installation and starts no gateway', async () => {
    const world = computer({ isInstalled: false, installs: false });
    const engine = await bootedEngine();

    await engine.installEngine();

    expect(engine.localEngineState().engine).toEqual({
      kind: 'failed',
      task: 'install',
      reason: 'The installation stopped with an error.',
      log: ['HTTP 503'],
    });
    expect(world.calls).not.toContain('engine_gateway_start');
  });

  // Report: the gateway stopped at once, and the app waited for it.
  it('shows the log at once when the gateway stops before it answers', async () => {
    const log = ['vis-agent: could not start the gateway: /usr/bin/vis-agent-native'];
    computer({ isInstalled: true, installs: true, gatewayFails: log });
    const engine = await bootedEngine();

    expect(engine.localEngineState().engine).toEqual({
      kind: 'failed',
      task: 'start',
      reason: 'The gateway stopped before it answered.',
      log,
    });
  });

  it('starts the gateway of an installed engine when the app opens', async () => {
    const world = computer({ isInstalled: true, installs: true });
    const engine = await bootedEngine();

    expect(world.calls).toContain('engine_gateway_start');
    expect(engine.localEngineState()).toMatchObject({
      engine: { kind: 'running' },
      isGatewayOpen: true,
      wantsPairing: false,
    });
  });

  // Report: the app paired with a gateway that asks for a token, and the gateway
  // refused each request ("Token missing or invalid").
  it('pairs with a gateway that asks for a token only with the token of this computer', async () => {
    computer({ isInstalled: true, installs: true, token: 'secret', saved: 'secret' });
    expect((await bootedEngine()).localEngineState()).toMatchObject({
      isGatewayOpen: true,
      gatewayToken: 'secret',
    });

    computer({ isInstalled: true, installs: true, token: 'secret' });
    expect((await bootedEngine()).localEngineState()).toMatchObject({
      engine: { kind: 'running' },
      isGatewayOpen: false,
      gatewayToken: null,
    });
  });

  // Report: the gateway restarted with `--pair` while the desktop ran, and the
  // desktop showed "Reconnecting" until the person paired it again by hand.
  it('reads the token again when the gateway of this computer starts to ask for one', async () => {
    const start: Parameters<typeof computer>[0] = { isInstalled: true, installs: true, saved: 'secret' };
    computer(start);
    const engine = await bootedEngine();
    expect(engine.localEngineState().gatewayToken).toBeNull();

    start.token = 'secret';
    const { GatewayClient } = await import('./gateway');
    await new GatewayClient({ url: 'http://127.0.0.1:7890' })
      .capabilities(undefined, { force: true })
      .catch(() => {});

    await vi.waitFor(() =>
      expect(engine.localEngineState()).toMatchObject({ isGatewayOpen: true, gatewayToken: 'secret' }),
    );
  });

  // Report: a dev build at the newest commit of main showed the Update button.
  it('finds an update for a dev build only when main has a newer commit', async () => {
    const installed = { isInstalled: true, installs: true, build: 'c0ffee' };

    computer({ ...installed, newest: { track: 'dev', build: 'c0ffee' } });
    let engine = await bootedEngine();
    expect(engine.hasEngineUpdate(engine.localEngineState().engine)).toBe(false);

    computer({ ...installed, newest: { track: 'dev', build: 'decade' } });
    engine = await bootedEngine();
    expect(engine.hasEngineUpdate(engine.localEngineState().engine)).toBe(true);
  });

  it('compares versions by number', async () => {
    const { isNewerVersion } = await import('./local-engine');
    expect(isNewerVersion('0.5.10', '0.5.9')).toBe(true);
    expect(isNewerVersion('0.5.20', '0.5.21')).toBe(false);
  });
});
