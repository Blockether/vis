import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { afterEach, describe, expect, it, vi } from 'vitest';
import {
  devConnectionStorageScript,
  discoverDevGatewayConnections,
  prependHeadScript,
  sameOriginConnectionStorageScript,
} from './dev-gateway.ts';

const tempDirs = [];

function registryDir() {
  const dir = mkdtempSync(join(tmpdir(), 'vis-companion-dev-gateway-'));
  tempDirs.push(dir);
  return dir;
}

function writeRegistry(dir, name, fields) {
  const entry = JSON.stringify({
    db: fields.db,
    created_at: fields.createdAt,
    pid: fields.pid,
    port: fields.port,
    host: fields.host,
    secret: fields.secret,
  });
  writeFileSync(join(dir, `${name}.json`), entry);
  // The boot record next to an entry is not an entry.
  writeFileSync(join(dir, `${name}.boot.json`), '{}');
}

afterEach(() => {
  for (const dir of tempDirs.splice(0)) rmSync(dir, { recursive: true, force: true });
});

describe('companion dev gateway discovery', () => {
  it('turns every live registry into an authenticated browser connection, newest first', async () => {
    const dir = registryDir();
    writeRegistry(dir, 'older', {
      db: '/tmp/older/vis.db',
      createdAt: 10,
      pid: 101,
      port: 7890,
      host: '0.0.0.0',
      secret: 'older-token',
    });
    writeRegistry(dir, 'newer', {
      db: '/tmp/newer/vis.db',
      createdAt: 20,
      pid: 202,
      port: 8790,
      host: '::',
      secret: 'newer-token',
    });
    writeRegistry(dir, 'stale', {
      db: '/tmp/stale/vis.db',
      createdAt: 30,
      pid: 303,
      port: 9790,
      host: '127.0.0.1',
      secret: 'stale-token',
    });

    expect(
      await discoverDevGatewayConnections({
        registryDir: dir,
        probeGateway: (connection) => !connection.url.endsWith(':9790'),
      }),
    ).toEqual([
      { url: 'http://[::1]:8790', token: 'newer-token' },
      { url: 'http://127.0.0.1:7890', token: 'older-token' },
    ]);
  });

  it('seeds both storage mirrors before the application reads its first frame', () => {
    const connections = [
      { url: 'http://127.0.0.1:7890', token: 'token-one' },
      { url: 'http://127.0.0.1:8790', token: 'token-two' },
    ];
    const values = new Map();
    const localStorage = {
      setItem(key, value) {
        values.set(key, value);
      },
    };

    new Function('localStorage', devConnectionStorageScript(connections))(localStorage);

    const encoded = JSON.stringify(connections);
    expect(values.get('vis.connections')).toBe(encoded);
    expect(values.get('CapacitorStorage.vis.connections')).toBe(encoded);
    expect(values.get('vis.primaryConnection')).toBe(connections[0].url);
    expect(values.get('CapacitorStorage.vis.primaryConnection')).toBe(connections[0].url);
    expect(values.get('vis.activeConnection')).toBe(connections[0].url);
    expect(values.get('CapacitorStorage.vis.activeConnection')).toBe(connections[0].url);
  });

  it('clears stale dev pairings when no registered gateway answers', () => {
    const values = new Map([
      ['vis.connections', '[{"url":"http://127.0.0.1:9999","token":"old"}]'],
      ['vis.primaryConnection', 'http://127.0.0.1:9999'],
    ]);
    const localStorage = {
      setItem(key, value) {
        values.set(key, value);
      },
    };

    new Function('localStorage', devConnectionStorageScript([]))(localStorage);

    expect(values.get('vis.connections')).toBe('[]');
    expect(values.get('CapacitorStorage.vis.connections')).toBe('[]');
    expect(values.get('vis.primaryConnection')).toBe('');
    expect(values.get('vis.activeConnection')).toBe('');
  });
  // Regression, turn 37: renaming a machine in its own header saved the label,
  // and the next page load put the address back — the dev seed rewrote
  // `vis.connections` from the registry alone and dropped every field the app
  // owns.
  it('keeps the name the human gave a machine', () => {
    const values = new Map([
      [
        'vis.connections',
        JSON.stringify([
          {
            url: 'http://127.0.0.1:7890',
            token: 'stale-token',
            label: 'tower',
            id: 'be2c15686eaef0f4',
          },
        ]),
      ],
    ]);
    const localStorage = {
      getItem(key) {
        return values.has(key) ? values.get(key) : null;
      },
      setItem(key, value) {
        values.set(key, value);
      },
    };

    new Function(
      'localStorage',
      devConnectionStorageScript([{ url: 'http://127.0.0.1:7890', token: 'fresh-token' }]),
    )(localStorage);

    expect(JSON.parse(values.get('vis.connections'))).toEqual([
      {
        url: 'http://127.0.0.1:7890',
        token: 'fresh-token',
        label: 'tower',
        id: 'be2c15686eaef0f4',
      },
    ]);
  });
});

describe('companion web build served by a gateway', () => {
  const origin = 'http://127.0.0.1:7890';

  function runSeed(entries) {
    const values = new Map(entries);
    const localStorage = {
      getItem(key) {
        return values.has(key) ? values.get(key) : null;
      },
      setItem(key, value) {
        values.set(key, value);
      },
    };
    new Function('localStorage', 'location', sameOriginConnectionStorageScript())(localStorage, {
      origin,
    });
    return values;
  }

  it('opens connected to the gateway that served the page', () => {
    const values = runSeed([]);

    const encoded = JSON.stringify([{ url: origin }]);
    expect(values.get('vis.connections')).toBe(encoded);
    expect(values.get('CapacitorStorage.vis.connections')).toBe(encoded);
    expect(values.get('vis.primaryConnection')).toBe(origin);
    expect(values.get('CapacitorStorage.vis.primaryConnection')).toBe(origin);
    expect(values.get('vis.activeConnection')).toBe(origin);
    expect(values.get('CapacitorStorage.vis.activeConnection')).toBe(origin);
  });

  it('keeps other machines, their tokens and the current choice', () => {
    const remote = { url: 'https://gateway.example.com', token: 'remote-token', label: 'tower' };
    const values = runSeed([
      ['CapacitorStorage.vis.connections', JSON.stringify([remote])],
      ['CapacitorStorage.vis.primaryConnection', remote.url],
      ['CapacitorStorage.vis.activeConnection', remote.url],
    ]);

    expect(JSON.parse(values.get('CapacitorStorage.vis.connections'))).toEqual([
      { url: origin },
      remote,
    ]);
    expect(values.get('vis.connections')).toBe(values.get('CapacitorStorage.vis.connections'));
    expect(values.get('CapacitorStorage.vis.primaryConnection')).toBe(remote.url);
    expect(values.get('CapacitorStorage.vis.activeConnection')).toBe(remote.url);
  });

  it('leaves an already saved gateway untouched', () => {
    const saved = JSON.stringify([{ url: origin, token: 'kept-token', label: 'laptop' }]);
    const values = runSeed([
      ['vis.connections', saved],
      ['vis.primaryConnection', origin],
      ['vis.activeConnection', origin],
    ]);

    expect(values.get('vis.connections')).toBe(saved);
    expect(values.has('CapacitorStorage.vis.connections')).toBe(false);
    expect(values.get('vis.activeConnection')).toBe(origin);
  });
});

// The dev web stood at the address of the gateway, open to other devices, and Vite would
// have put the token into the page and cleared the pairing of the phone.
describe('companion dev server shown at the address of a gateway', () => {
  afterEach(() => vi.unstubAllEnvs());

  it('puts no token into the page and keeps the saved machines', async () => {
    vi.stubEnv('VIS_DEV_AT_GATEWAY', '1');
    const { default: config } = await import('../vite.config.ts');
    const { plugins } = await config({ command: 'serve', mode: 'development' });
    const seed = plugins.flat().find((plugin) => plugin?.name === 'vis-dev-gateway-autoconnect');
    const { designRequest } = await import('./design-server.ts');
    const page = path => seed.transformIndexHtml('', { path });
    expect(page('/design.html')).toEqual([]);
    expect(designRequest.run(true, () => page('/index.html'))).toEqual([]);
    const [script] = page('/index.html');
    expect(script.children).toBe(sameOriginConnectionStorageScript());
    expect(script.children).not.toContain('token');
  });
});

describe('prependHeadScript', () => {
  it.each([
    [
      'before other head content',
      '<!doctype html><html lang="en"><head data-app="vis">\n<meta charset="UTF-8" /><script type="module" src="/assets/index.js"></script></head><body></body></html>',
      '<!doctype html><html lang="en"><head data-app="vis"><script>seed()</script>\n<meta charset="UTF-8" /><script type="module" src="/assets/index.js"></script></head><body></body></html>',
    ],
    ['first on a page without a head', '<p>Offline</p>', '<script>seed()</script><p>Offline</p>'],
    [
      'in the head after a header',
      '<header>Menu</header><HEAD></HEAD>',
      '<header>Menu</header><HEAD><script>seed()</script></HEAD>',
    ],
  ])('puts the seed %s', (_case, html, expected) => {
    expect(prependHeadScript(html, 'seed()')).toBe(expected);
  });
});
