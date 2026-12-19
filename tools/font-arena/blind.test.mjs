import { test } from 'node:test';
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { pairs } from './tournament.mjs';

test('blind ballot uses anonymous slots and font URLs', async (t) => {
  const home = mkdtempSync(join(tmpdir(), 'arena-test-'));
  const catalog = JSON.parse(readFileSync(new URL('fonts.json', import.meta.url)));
  for (const [name, [, , count]] of Object.entries(catalog)) {
    const dir = join(home, 'fonts', name);
    mkdirSync(dir, { recursive: true });
    writeFileSync(join(dir, 'LICENSE'), 'notice');
    for (const weight of count === 5 ? [400, 600] : [400]) {
      for (const set of ['latin', 'latin-ext'])
        writeFileSync(join(dir, name + '-' + set + '-' + weight + '-normal.woff2'), 'test');
    }
  }
  const port = 49000 + Math.floor(Math.random() * 10000);
  const server = spawn(process.execPath, ['server.mjs'], {
    cwd: import.meta.dirname,
    env: { ...process.env, PORT: String(port), ARENA_HOME: home, ARENA_LAN: '' },
  });
  t.after(() => {
    server.kill();
    rmSync(home, { recursive: true, force: true });
  });
  await once(server.stdout, 'data');
  const url = 'http://127.0.0.1:' + port;
  const get = (path) => fetch(url + '/' + path).then((r) => r.text());
  const post = async (path, data) =>
    fetch(url + '/' + path, {
      method: 'POST',
      headers: { Origin: url, 'Content-Type': 'application/json' },
      body: JSON.stringify(data),
    });
  const first = JSON.parse(await get('state'));
  assert.equal(Object.keys(first.pairs).length, 2);
  assert.deepEqual(first.match, [0, 1]);
  const content = (await Promise.all(['', 'ui.js', 'style.css', 'fonts.css', 'state'].map(get))).join(' ');
  for (const name of pairs.flat()) {
    assert.ok(!content.includes(name), name);
    assert.ok(!content.includes(name.toLowerCase().replaceAll(' ', '-') + '-latin-'));
  }
  assert.doesNotMatch(content, /Typografia|Pokaż nazwy|Ukryj nazwy/);
  assert.equal((await post('vote', { win: 1, done: 0 })).status, 200);
  assert.equal((await post('vote', { win: 0, done: 0 })).status, 409);
  assert.deepEqual((await (await post('undo', { done: 1 })).json()).pairs, first.pairs);
});
