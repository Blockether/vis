import { createServer } from 'node:http';
import { DatabaseSync } from 'node:sqlite';
import { readFileSync, mkdirSync, existsSync } from 'node:fs';
import { join } from 'node:path';
import { homedir } from 'node:os';
import { randomUUID } from 'node:crypto';
import { spawn } from 'node:child_process';
import { pairs, draw, selection, ballot, ranking } from './tournament.mjs';

const home = process.env.ARENA_HOME || join(homedir(), '.local/share/vis-font-arena');
const port = Number(process.env.PORT || 47831);
const host = '127.0.0.1';
const read = (file) => readFileSync(new URL(file, import.meta.url), 'utf8');
const catalog = JSON.parse(read('fonts.json'));
const sample = JSON.parse(
  existsSync(join(home, 'sample.json'))
    ? readFileSync(join(home, 'sample.json'), 'utf8')
    : read('sample.json'),
);
mkdirSync(home, { recursive: true, mode: 0o700 });
const db = new DatabaseSync(join(home, 'votes.sqlite'));
db.exec(`
  PRAGMA journal_mode = WAL;
  CREATE TABLE IF NOT EXISTS arena(id INTEGER PRIMARY KEY, seed TEXT, catalog TEXT, phase TEXT);
  CREATE TABLE IF NOT EXISTS voters(id TEXT PRIMARY KEY, name TEXT UNIQUE, schedule TEXT);
  CREATE TABLE IF NOT EXISTS votes(voter TEXT, pos INTEGER, win INTEGER, lose INTEGER,
    voted_at INTEGER, PRIMARY KEY(voter,pos));
`);
const sql = (s) => db.prepare(s);
sql("INSERT OR IGNORE INTO arena VALUES (1,?,?,'solo')").run(JSON.stringify(draw()), JSON.stringify(pairs));
const game = () => sql('SELECT * FROM arena WHERE id=1').get();
if (game().catalog !== JSON.stringify(pairs)) throw Error('This database uses another font list.');
const seed = JSON.parse(game().seed);
const votes = (id) => sql('SELECT win,lose FROM votes WHERE voter=? ORDER BY pos').all(id);
const solo = () =>
  selection(
    seed,
    votes('owner').map((v) => v.win),
  );
const voter = (id) => sql('SELECT * FROM voters WHERE id=?').get(id);
const participants = () =>
  sql(
    'SELECT name, count(pos) AS done FROM voters LEFT JOIN votes ON votes.voter=voters.id GROUP BY voters.id ORDER BY voters.rowid',
  ).all();
const results = () =>
  ranking(
    solo().finalists,
    sql('SELECT id FROM voters')
      .all()
      .map(({ id }) => votes(id).map((v) => [v.win, v.lose])),
  );
const assets = new Map([
  ['', ['text/html; charset=utf-8', read('index.html')]],
  ['ui.js', ['text/javascript; charset=utf-8', read('ui.js')]],
  ['style.css', ['text/css', read('style.css')]],
]);
let css = '';
for (const [family, [, , count]] of Object.entries(catalog)) {
  const folder = join(home, 'fonts', family);
  assets.set('license/' + family, ['text/plain; charset=utf-8', readFileSync(join(folder, 'LICENSE'))]);
  for (const weight of count === 5 ? [400, 600] : [400]) {
    for (const subset of ['latin', 'latin-ext']) {
      const file = family + '-' + subset + '-' + weight + '-normal.woff2';
      assets.set(file, ['font/woff2', readFileSync(join(folder, file))]);
      const range =
        subset === 'latin-ext' ? 'U+0100-024F,U+1E00-1EFF' : 'U+0000-00FF,U+2000-206F,U+20AC,U+2190-21FF';
      css += `@font-face{font-family:"${family}";font-weight:${weight};src:url("${file}") format("woff2");unicode-range:${range};font-display:swap}\n`;
    }
  }
}
assets.set('fonts.css', ['text/css', css]);

let tunnel, invite, tunnelError, guestServer;
function stop() {
  invite = null;
  tunnel?.kill();
  tunnel = null;
  guestServer?.close();
  guestServer?.closeAllConnections();
  guestServer = null;
}
function share() {
  if (tunnel || guestServer) return;
  const key = randomUUID();
  tunnelError = null;
  const server = (guestServer = createServer(handler(key)));
  server.listen(0, host, () => {
    if (server !== guestServer) return;
    const child = (tunnel = spawn(
      'cloudflared',
      ['tunnel', '--no-autoupdate', '--url', 'http://' + host + ':' + server.address().port],
      { stdio: ['ignore', 'ignore', 'pipe'] },
    ));
    let log = '';
    child.stderr.on('data', (chunk) => {
      log = (log + chunk).slice(-4096);
      const url = log.match(/https:\/\/[a-z0-9-]+\.trycloudflare\.com/);
      if (url && child === tunnel) invite = url[0] + '/' + key + '/';
    });
    const fail = () => {
      if (child === tunnel) {
        stop();
        tunnelError = 'Tunel nie działa. Uruchom go ponownie.';
      }
    };
    child.on('error', fail);
    child.on('exit', fail);
    setTimeout(() => {
      if (!invite) fail();
    }, 45000).unref();
  });
}

function state(admin, id) {
  const phase = game().phase;
  const user = admin ? null : voter(id);
  if (!admin && !user) {
    if (phase !== 'closed') return { login: true, phase };
    const ranking = results().slice(0, 5);
    return {
      admin,
      phase,
      done: 50,
      total: 50,
      sample,
      ranking,
      pairs: Object.fromEntries(ranking.map(({ id }) => [id, pairs[id]])),
    };
  }
  const done = votes(id).length;
  const match = admin ? solo().match : JSON.parse(user.schedule)[done];
  const visible = admin ? pairs : Object.fromEntries(solo().finalists.map((i) => [i, pairs[i]]));
  const base = {
    admin,
    phase,
    done,
    total: admin ? 80 : 50,
    name: user?.name,
    sample,
    pairs: visible,
    match,
  };
  if (admin && !match)
    Object.assign(base, {
      participants: participants(),
      invite,
      tunnelError,
      starting: !!guestServer && !invite,
    });
  if ((admin && !match) || phase === 'closed') base.ranking = results();
  return base;
}

function handler(key) {
  const admin = !key;
  const prefix = admin ? '/' : '/' + key + '/';
  return async (req, res) => {
    res.setHeader('Cache-Control', 'no-store');
    res.setHeader('Referrer-Policy', 'no-referrer');
    res.setHeader('X-Content-Type-Options', 'nosniff');
    res.setHeader(
      'Content-Security-Policy',
      "default-src 'self'; style-src 'self' 'unsafe-inline'; frame-ancestors 'none'; base-uri 'none'; object-src 'none'",
    );
    const send = (code, body) => {
      res.writeHead(code, { 'Content-Type': 'application/json; charset=utf-8' });
      res.end(JSON.stringify(body));
    };
    const error = (msg, code = 400) => send(code, { error: msg });
    try {
      if (admin && ![host + ':' + port, 'localhost:' + port].includes(req.headers.host))
        return error('Host', 403);
      if (!req.url.startsWith(prefix)) return error('Brak strony', 404);
      const path = req.url.slice(prefix.length);
      const asset = assets.get(path);
      if (req.method === 'GET' && asset) {
        if (asset[0] === 'font/woff2') res.setHeader('Cache-Control', 'private, max-age=86400');
        res.writeHead(200, { 'Content-Type': asset[0] });
        return res.end(asset[1]);
      }
      let id = admin ? 'owner' : req.headers.cookie?.match(/(?:^|; )arena=([a-f0-9-]{36})(?:;|$)/)?.[1] || '';
      if (req.method === 'GET' && path === 'state') return send(200, state(admin, id));
      if (
        req.method !== 'POST' ||
        req.headers['content-type'] !== 'application/json' ||
        req.headers.origin !== (admin ? 'http://' : 'https://') + req.headers.host
      )
        return error('Brak dostępu', 403);
      let raw = '';
      for await (const part of req) {
        raw += part;
        if (raw.length > 1024) return error('Za długie dane');
      }
      const data = JSON.parse(raw);
      const phase = game().phase;
      if (admin && path === 'share' && solo().finalists) {
        if (phase === 'solo') sql("UPDATE arena SET phase='group'").run();
        share();
      } else if (admin && path === 'stop') {
        stop();
      } else if (
        admin &&
        path === 'finish' &&
        phase === 'group' &&
        participants().filter((p) => p.done === 50).length >= 2
      ) {
        sql("UPDATE arena SET phase='closed'").run();
      } else if (!admin && path === 'join' && phase === 'group' && !voter(id)) {
        const name = String(data.name || '')
          .trim()
          .normalize('NFC');
        if (!/^[\p{L}\p{N} ._-]{1,28}$/u.test(name)) return error('Podaj imię do 28 znaków.');
        const people = participants();
        if (people.some((p) => p.name.toLowerCase() === name.toLowerCase()))
          return error('Imię zajęte. Wróć do pierwszej przeglądarki lub dodaj inicjał.');
        if (people.length >= 100) return error('Lista jest pełna.');
        id = randomUUID();
        sql('INSERT INTO voters VALUES (?,?,?)').run(id, name, JSON.stringify(ballot(solo().finalists)));
        res.setHeader(
          'Set-Cookie',
          'arena=' + id + '; HttpOnly; Secure; SameSite=Lax; Path=/; Max-Age=2592000',
        );
      } else if (
        (admin ? phase === 'solo' : phase === 'group' && voter(id)) &&
        ['vote', 'undo'].includes(path)
      ) {
        const { match, done } = state(admin, id);
        if (data.done !== done) return error('Wynik zmienił się. Odświeżono stan.', 409);
        if (path === 'undo' && done > 0) {
          sql('DELETE FROM votes WHERE voter=? AND pos=?').run(id, done - 1);
        } else if (path === 'vote' && match?.includes(data.win)) {
          sql('INSERT INTO votes VALUES (?,?,?,?,?)').run(
            id,
            done,
            data.win,
            match.find((x) => x !== data.win),
            Date.now(),
          );
        } else return error('Nieaktualna para', 409);
      } else return error('Głosowanie niedostępne', 403);
      send(200, state(admin, id));
    } catch (e) {
      console.error(e.message);
      error('Nie udało się wykonać operacji.');
    }
  };
}
process.on('exit', stop);
process.on('SIGTERM', () => process.exit());
process.on('SIGINT', () => process.exit());
createServer(handler(null)).listen(port, host, () => console.log('http://' + host + ':' + port));
