/** Trusted local Node host only. Plugin frames and sandboxed workers have no process access. */
import { createHash, randomUUID } from 'node:crypto';
import { existsSync, mkdirSync, readFileSync, readdirSync, renameSync, writeFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { rankXPages, xSearchPlan } from '../../apps/vis-companion/src/plugins/x-search.ts';

type Tab = Readonly<{ id: string; profile: string }>;
const source = fileURLToPath(new URL('../../apps/vis-companion/native/desktop/BrowserHost.swift', import.meta.url));

function executable() {
  if (process.platform !== 'darwin') throw Error('Vis Browser requires macOS 14+ and Swift.');
  const digest = createHash('sha256').update(readFileSync(source)).digest('hex');
  const dir = join(homedir(), '.vis', 'browser', 'bin', digest);
  const target = join(dir, 'vis-browser');
  if (!existsSync(target)) {
    mkdirSync(dir, { recursive: true, mode: 0o700 });
    const output = join(dir, randomUUID());
    execFileSync('/usr/bin/swiftc', [source, '-o', output], { timeout: 90000 });
    renameSync(output, target);
  }
  return target;
}

export function createBrowser({ root = join(homedir(), '.vis', 'browser', 'profiles') } = {}) {
  mkdirSync(root, { recursive: true, mode: 0o700 });
  const tabs = new Map<string, Tab>();
  function key(name: string) {
    if (!name || name !== name.trim() || name.length > 40 || /[\r\n\t\0]/.test(name)) throw Error('Invalid profile name');
    return Buffer.from(name.normalize().toLowerCase()).toString('hex') + '.profile';
  }
  function create(name: string) {
    const file = join(root, key(name));
    try {
      writeFileSync(file, randomUUID() + '\n' + name, { flag: 'wx', mode: 0o600 });
    } catch (error) {
      if (error instanceof Error && 'code' in error && error.code === 'EEXIST') throw Error('Profile already exists');
      throw error;
    }
  }
  function list() {
    return readdirSync(root).filter(file => file.endsWith('.profile')).map(file => {
      const [id, name] = readFileSync(join(root, file), 'utf8').split('\n');
      if (key(name) !== file || !/^[a-f0-9]{8}-(?:[a-f0-9]{4}-){3}[a-f0-9]{12}$/.test(id)) throw Error('Invalid browser profile');
      return { id, name };
    }).sort((a,b) => a.name.localeCompare(b.name));
  }
  if (!list().some(p => p.name === 'Default')) create('Default');
  function profile(name: string) {
    const item = list().find(p => p.name === name);
    if (!item) throw Error('Unknown profile');
    return item;
  }
  function current(id: string) {
    const tab = tabs.get(id);
    if (!tab) throw Error('Unknown tab');
    return tab;
  }
  function open(name = 'Default') {
    const tab = Object.freeze({ id: randomUUID(), profile: profile(name).name });
    tabs.set(tab.id, tab);
    return tab;
  }
  function use(id: string, name: string) {
    const tab = current(id);
    if (tab.profile === name) return tab;
    const next = open(name);
    tabs.delete(id);
    return next;
  }
  function run(name: string, operation: 'scan' | 'sign-in') {
    const store = profile(name);
    return execFileSync(executable(), operation === 'sign-in' ? ['--sign-in'] : [], {
      input: JSON.stringify({ profile: store.id, ...xSearchPlan() }),
      encoding: 'utf8', timeout: operation === 'scan' ? 100000 : 0, maxBuffer: 1024 * 1024,
      stdio: ['pipe', 'pipe', 'pipe'],
    });
  }
  function scanX(id: string) {
    const pages: unknown = JSON.parse(run(current(id).profile, 'scan'));
    if (typeof pages === 'string') throw Error(pages);
    if (!Array.isArray(pages) || !pages.every(page => Array.isArray(page) && page.every(row => typeof row === 'string'))) {
      throw Error('Invalid Vis Browser reply');
    }
    return rankXPages(pages);
  }
  return {
    profiles: { list: () => list().map(p => p.name), create, use,
      signInX(name: string) {
        if (JSON.parse(run(name, 'sign-in')) !== 'Closed') throw Error('Could not open X sign-in');
      },
    },
    tabs: { list: () => [...tabs.values()], open, close(id: string) { tabs.delete(current(id).id); } },
    scanX,
  };
}
