import { execFileSync, spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { expect, it } from 'vitest';
import type { PluginPackage } from 'vis-sdk-ts/contract';
import kanban from '../kanban/contract.json';

it('lets the gateway define the invocation envelope and builds the read request from a description', () => {
  expect(kanban['x-plugin']).toMatchObject({ id: 'kanban', state: 'board', read: expect.any(String) });
  expect(kanban.$defs).not.toHaveProperty('request');
  expect(kanban.$defs).not.toHaveProperty('invocation');
});

it('rejects duplicate host definitions and invalid manifest fields before bundling', () => {
  const directory = mkdtempSync(join(tmpdir(), 'vis-sdk-ts-'));
  try {
    const reject = (schema: object, reason: string) => {
      writeFileSync(join(directory, 'contract.json'), JSON.stringify(schema));
      const build = spawnSync(process.execPath, [resolve('sdk/build.mjs'), directory], { encoding: 'utf8' });
      expect(build.status).not.toBe(0);
      expect(build.stderr).toContain(reason);
    };
    reject({ ...kanban, $defs: { ...kanban.$defs, invocation: {} } }, 'reserved');
    const rule = { action: 'add', method: 'POST', url: 'https://api.example.com/items' };
    for (const network of [[rule, rule], [{ ...rule, action: 'read' }], [{ ...rule, action: 'missing' }],
      [{ ...rule, token: 'forbidden' }], [{ ...rule, method: 'TRACE' }], [{ ...rule, bearer: 1 }],
      ...['http://a.com/', 'https://a.com:443/', 'https://a.com/#t', 'https://a.com/?q', 'https://a.com/../b',
        'https://127.0.0.1/', 'https://a@b.com/', 'https://a.com/%2e'].map(url => [{ ...rule, url }])]) {
      reject({ ...kanban, 'x-plugin': { ...kanban['x-plugin'], network } }, 'network');
    }
    reject({ ...kanban, 'x-plugin': { ...kanban['x-plugin'], grants: ['add'] } }, 'grants');
    const add = kanban.$defs.action.oneOf[0];
    const action = { oneOf: [{ ...add, required: ['kind'] }] };
    reject({ ...kanban, $defs: { ...kanban.$defs, action } }, 'require every action argument');
    reject({ ...kanban, title: 'a'.repeat(61) }, 'title');
    reject({ ...kanban, 'x-plugin': { ...kanban['x-plugin'], read: ' ' } }, 'description');
    reject({ ...kanban, 'x-plugin': { ...kanban['x-plugin'], state: 'missing' } }, 'state');
  } finally {
    rmSync(directory, { recursive: true, force: true });
  }
}, 30_000);

it('counts UTF-8 bytes separately for each gateway program', () => {
  const directory = mkdtempSync(join(tmpdir(), 'vis-sdk-ts-'));
  try {
    writeFileSync(join(directory, 'contract.json'), JSON.stringify(kanban));
    for (const name of ['server', 'worker']) {
      writeFileSync(join(directory, 'server.ts'), 'export default () => null;');
      writeFileSync(join(directory, name + '.ts'), 'export default () => "' + 'ó'.repeat(262_145) + '";');
      const build = spawnSync(process.execPath, [resolve('sdk/build.mjs'), directory], { encoding: 'utf8' });
      expect(build.status).not.toBe(0);
      expect(build.stderr).toContain('plugin ' + name);
    }
  } finally {
    rmSync(directory, { recursive: true, force: true });
  }
}, 30_000);

it('builds and typechecks the documented panel outside the checkout with one SDK link', () => {
  const temp = mkdtempSync(join(tmpdir(), 'vis-sdk-ts-'));
  const directory = join(temp, '.vis/plugins/notice');
  try {
    mkdirSync(join(directory, 'node_modules'), { recursive: true });
    symlinkSync(resolve('..'), join(directory, 'node_modules/vis-sdk-ts'), 'junction');
    const guide = readFileSync('PANEL.md', 'utf8');
    for (const name of ['package.json', 'tsconfig.json', 'contract.json', 'server.ts', 'web.tsx']) {
      const block = guide.split('### ' + name + '\n')[1]?.split('```')[1];
      if (!block) throw Error('Missing example for ' + name);
      writeFileSync(join(directory, name), block.slice(block.indexOf('\n') + 1));
    }
    // The stylesheet comes from Companion. Tailwind must also scan the app's own components.
    writeFileSync(join(directory, 'columns.tsx'), `
      import { cn } from 'vis-sdk-ts/lib/utils';
      export type TeamHook = typeof import('vis-sdk-ts/hooks/useAgentTeam').useAgentTeam;
      export const columns = cn("min-h-36 grid-cols-[3fr_2fr]");
    `);
    execFileSync(process.execPath, [resolve('sdk/build.mjs'), '.'], { cwd: directory });
    execFileSync(process.execPath, [resolve('node_modules/typescript/bin/tsc'), '-p', '.'], { cwd: directory });
    const pkg: PluginPackage = JSON.parse(readFileSync(join(directory, 'notice.visplugin'), 'utf8'));
    expect(pkg).not.toHaveProperty('worker');
    expect(pkg.manifest.actions.map(action => action.kind)).toEqual(['read', 'set']);
    expect(pkg.web).toContain('.min-h-36');
    expect(pkg.web).toContain('grid-template-columns:3fr 2fr');
  } finally {
    rmSync(temp, { recursive: true, force: true });
  }
}, 30_000);
