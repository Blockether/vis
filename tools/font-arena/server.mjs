import { createServer } from 'node:http';
import { DatabaseSync } from 'node:sqlite';
import { readFileSync, mkdirSync, existsSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { homedir } from 'node:os';
import { randomUUID } from 'node:crypto';
import { spawn } from 'node:child_process';
import {
  pairs,
  draw,
  spaceDraw,
  selection,
  ballot,
  ranking,
  placeEntry,
  placementOrder,
  runoffSchedule,
  runoffRanking,
} from './tournament.mjs';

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
  CREATE TABLE IF NOT EXISTS shortlist(pos INTEGER PRIMARY KEY, win INTEGER);
  CREATE TABLE IF NOT EXISTS invitations(id TEXT PRIMARY KEY);
  CREATE TABLE IF NOT EXISTS voters(id TEXT PRIMARY KEY, name TEXT UNIQUE, schedule TEXT);
  CREATE TABLE IF NOT EXISTS votes(voter TEXT, pos INTEGER, win INTEGER, lose INTEGER,
    voted_at INTEGER, PRIMARY KEY(voter,pos));
`);
const sql = (s) => db.prepare(s);
sql("INSERT OR IGNORE INTO arena VALUES (1,?,?,'solo')").run(JSON.stringify(draw()), JSON.stringify(pairs));
const game = () => sql('SELECT * FROM arena WHERE id=1').get();
if (game().catalog !== JSON.stringify(pairs)) {
  if (game().phase !== 'solo' || sql('SELECT count(*) AS n FROM votes').get().n)
    throw Error('This database uses another font list.');
  sql('UPDATE arena SET catalog=?, seed=? WHERE id=1').run(JSON.stringify(pairs), JSON.stringify(draw()));
}
// A browser may still be showing the next duel when the server restarts.
let seed = JSON.parse(game().seed);
if (!seed.spaced && game().phase === 'solo') {
  const done = sql("SELECT count(*) AS n FROM votes WHERE voter='owner'").get().n;
  seed = spaceDraw(seed, done);
  sql('UPDATE arena SET seed=? WHERE id=1').run(JSON.stringify(seed));
}
const shortlist = () => sql('SELECT win FROM shortlist ORDER BY pos').all();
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
// Preserve anonymous font URLs for open ballots across process restarts.
db.exec('CREATE TABLE IF NOT EXISTS aliases (asset TEXT PRIMARY KEY, token TEXT NOT NULL)');
const tokenFor = (asset) => {
  const existing = sql('SELECT token FROM aliases WHERE asset=?').get(asset);
  if (existing) return existing.token;
  const token = randomUUID();
  sql('INSERT INTO aliases VALUES (?,?)').run(asset, token);
  return token;
};
let css = '';
const aliases = new Map();
const notices = [];
for (const [family, [, , count]] of Object.entries(catalog)) {
  const folder = join(home, 'fonts', family);
  const alias = 'f' + tokenFor(family);
  aliases.set(family, alias);
  notices.push(readFileSync(join(folder, 'LICENSE'), 'utf8'));
  for (const weight of count === 5 ? [400, 600] : [400]) {
    for (const subset of ['latin', 'latin-ext']) {
      const file = family + '-' + subset + '-' + weight + '-normal.woff2';
      const url = tokenFor(file) + '.woff2';
      assets.set(url, ['font/woff2', readFileSync(join(folder, file))]);
      const range =
        subset === 'latin-ext' ? 'U+0100-024F,U+1E00-1EFF' : 'U+0000-00FF,U+2000-206F,U+20AC,U+2190-21FF';
      css += `@font-face{font-family:"${alias}";font-weight:${weight};src:url("${url}") format("woff2");unicode-range:${range};font-display:swap}\n`;
    }
  }
}
assets.set('notices', ['text/plain; charset=utf-8', notices.join('\n\n')]);
const anonymous = pairs.map((pair) =>
  pair.map((name) => aliases.get(name.toLowerCase().replaceAll(' ', '-'))),
);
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
const invitations = () => sql('SELECT id,name FROM invitations JOIN voters USING(id)').all();
function reserve(names) {
  if (
    !Array.isArray(names) ||
    names.length < 2 ||
    names.length > 100 ||
    names.some((name) => typeof name !== 'string' || !/^[\p{L}\p{N}._-]{1,28}$/u.test(name)) ||
    new Set(names).size !== names.length
  )
    return false;
  const finalists = solo().finalists;
  db.exec('BEGIN');
  try {
    for (const name of names) {
      const id = randomUUID();
      sql('INSERT INTO voters VALUES (?,?,?)').run(id, name, JSON.stringify(ballot(finalists)));
      sql('INSERT INTO invitations VALUES (?)').run(id);
    }
    sql("UPDATE arena SET phase='group'").run();
    db.exec('COMMIT');
    return true;
  } catch (e) {
    db.exec('ROLLBACK');
    throw e;
  }
}
function share() {
  if (tunnel || guestServer) return;
  const key = randomUUID();
  tunnelError = null;
  const reserved = invitations().length > 0;
  const server = (guestServer = createServer(handler(key, false, reserved)));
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

function current(id) {
  const done = votes(id).length;
  const match = id === 'owner' ? solo().match : JSON.parse(voter(id).schedule)[done];
  return { match, done };
}

function state(admin, id, phone) {
  const phase = game().phase;
  const owner = admin || phone;
  const user = owner ? null : voter(id);
  if (!owner && !user && phase !== 'closed') return { login: true, phase };
  const { done, match } = owner || user ? current(id) : { done: 50 };
  const { note, activity, thinking, code } = sample;
  const base = {
    admin,
    phone,
    phase,
    done,
    total: owner ? 80 : 50,
    sample: { note, activity, thinking, code },
  };
  if (match && phase !== 'closed') {
    return { ...base, match: [0, 1], pairs: match.map((i) => anonymous[i]) };
  }
  if (admin)
    Object.assign(base, {
      participants: participants(),
      links: invite ? invitations().map(({ id, name }) => ({ name, url: invite + id + '/' })) : [],
      invite,
      tunnelError,
      starting: !!guestServer && !invite,
    });
  if (owner || phase === 'closed') {
    if (phase === 'solo') {
      const finalists = solo().finalists;
      base.pairs = finalists.map((id) => anonymous[id]);
      base.personal = shortlist().map(({ win }) => finalists.indexOf(win));
      return base;
    }
    const rows = results().slice(0, phase === 'closed' ? 5 : 20);
    base.pairs = rows.map(({ id }) => anonymous[id]);
    base.ranking = rows.map(({ wins }, id) => ({ id, wins }));
  }
  return base;
}

const runoff = process.env.ARENA_RUNOFF === '1';
const runoffCard = (token) => sql('SELECT * FROM runoff WHERE token=?').get(token);
const placement = (token) => sql('SELECT * FROM placements WHERE token=?').get(token);
function placementState(card) {
  const { note, activity, thinking, code } = sample;
  return {
    phase: 'places',
    sample: { note, activity, thinking, code },
    pairs: JSON.parse(card.entries).map((id) => anonymous[id]),
    places: JSON.parse(card.places),
    order: placementOrder(JSON.parse(card.places)),
  };
}

function runoffState(card) {
  const answers = JSON.parse(card.answers);
  const done = answers.length;
  const match = JSON.parse(card.schedule)[done];
  const { note, activity, thinking, code } = sample;
  return {
    phase: 'runoff',
    done,
    total: 15,
    sample: { note, activity, thinking, code },
    match: match?.map((_, i) => i),
    pairs: match?.map((id) => anonymous[id]),
  };
}

function recordRunoff(token, path, data) {
  const card = runoffCard(token);
  const answers = JSON.parse(card.answers);
  const pos = answers.length;
  if (data.done !== pos) return false;
  if (path === 'undo' && pos > 0) answers.pop();
  else if (path === 'vote' && pos < 10 && [0, 1].includes(data.win)) answers.push(data.win);
  else if (path === 'vote' && pos >= 10 && pos < 15 && [1, 2, 3, 4, 5].includes(data.rating))
    answers.push(data.rating);
  else return false;
  return (
    sql('UPDATE runoff SET answers=? WHERE token=? AND answers=?').run(
      JSON.stringify(answers),
      token,
      card.answers,
    ).changes === 1
  );
}

function handler(key, phone = false, reserved = false) {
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
      if (phone && req.headers.host !== process.env.ARENA_LAN + ':' + port) return error('Host', 403);
      if (!req.url.startsWith(prefix)) return error('Brak strony', 404);
      let path = req.url.slice(prefix.length);
      let token, sheet;
      if (reserved) {
        token = path.match(/^([a-f0-9-]{36})\//)?.[1];
        if (token && runoff) sheet = placement(token);
        if (!token || !(runoff ? sheet || runoffCard(token) : voter(token))) return error('Brak strony', 404);
        path = path.slice(token.length + 1);
      }
      const asset = assets.get(path);
      if (req.method === 'GET' && asset) {
        if (asset[0] === 'font/woff2') {
          res.setHeader('Cache-Control', 'private, max-age=86400');
          res.setHeader('Link', '<notices>; rel="license"');
        }
        res.writeHead(200, { 'Content-Type': asset[0] });
        return res.end(asset[1]);
      }
      let id =
        admin || phone
          ? 'owner'
          : token || req.headers.cookie?.match(/(?:^|; )arena=([a-f0-9-]{36})(?:;|$)/)?.[1] || '';
      if (req.method === 'GET' && path === 'state')
        return send(
          200,
          sheet ? placementState(sheet) : runoff ? runoffState(runoffCard(token)) : state(admin, id, phone),
        );
      if (
        req.method !== 'POST' ||
        req.headers['content-type'] !== 'application/json' ||
        req.headers.origin !== (admin || phone ? 'http://' : 'https://') + req.headers.host
      )
        return error('Brak dostępu', 403);
      let raw = '';
      for await (const part of req) {
        raw += part;
        if (raw.length > 1024) return error('Za długie dane');
      }
      const data = JSON.parse(raw);
      if (sheet) {
        const next = placeEntry(JSON.parse(sheet.places), data.slot, data.rank);
        if (
          path !== 'place' ||
          !next ||
          JSON.stringify(data.places) !== sheet.places ||
          !sql('UPDATE placements SET places=? WHERE token=? AND places=?').run(
            JSON.stringify(next),
            token,
            sheet.places,
          ).changes
        )
          return error('Karta zmieniła się. Odśwież stronę.', 409);
        return send(200, placementState(placement(token)));
      }
      if (runoff) {
        if (!recordRunoff(token, path, data)) return error('Nieaktualna karta', 409);
        return send(200, runoffState(runoffCard(token)));
      }
      const phase = game().phase;
      if (admin && path === 'share' && solo().finalists) {
        if (data.names !== undefined) {
          if (phase !== 'solo' || !reserve(data.names)) return error('Nie można utworzyć kart', 409);
        } else if (phase === 'solo') sql("UPDATE arena SET phase='group'").run();
        share();
      } else if (admin && path === 'stop') {
        stop();
      } else if (
        admin &&
        path === 'finish' &&
        phase === 'group' &&
        participants().filter((p) => p.done === 50).length >= (invitations().length || 2)
      ) {
        sql("UPDATE arena SET phase='closed'").run();
      } else if (!admin && !phone && path === 'join' && phase === 'group' && !voter(id)) {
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
        (admin || phone ? phase === 'solo' : phase === 'group' && voter(id)) &&
        ['vote', 'undo'].includes(path)
      ) {
        if (data.personal === true) {
          const finalists = (admin || phone) && solo().finalists;
          const pos = shortlist().length;
          if (!finalists || data.done !== pos) return error('Nieaktualna para', 409);
          if (path === 'undo' && pos > 0) sql('DELETE FROM shortlist WHERE pos=?').run(pos - 1);
          else if (path === 'vote' && pos < 10 && [0, 1].includes(data.win))
            sql('INSERT INTO shortlist VALUES (?,?)').run(pos, finalists[2 * pos + data.win]);
          else return error('Nieaktualna para', 409);
          return send(200, state(admin, id, phone));
        }
        if ((admin || phone) && shortlist().length) return error('Trwa kolejna runda', 409);
        const { match, done } = current(id);
        if (data.done !== done) return error('Wynik zmienił się. Odświeżono stan.', 409);
        if (path === 'undo' && done > 0) {
          sql('DELETE FROM votes WHERE voter=? AND pos=?').run(id, done - 1);
        } else if (path === 'vote' && match && [0, 1].includes(data.win)) {
          sql('INSERT INTO votes VALUES (?,?,?,?,?)').run(
            id,
            done,
            match[data.win],
            match[1 - data.win],
            Date.now(),
          );
        } else return error('Nieaktualna para', 409);
      } else return error('Głosowanie niedostępne', 403);
      send(200, state(admin, id, phone));
    } catch (e) {
      console.error(e.message);
      error('Nie udało się wykonać operacji.');
    }
  };
}
process.on('exit', stop);
process.on('SIGTERM', () => process.exit());
process.on('SIGINT', () => process.exit());
if (runoff) {
  if (game().phase !== 'closed' || !invitations().length) throw Error('Finish the named group ballot first');
  db.exec(`CREATE TABLE IF NOT EXISTS runoff(
    voter TEXT PRIMARY KEY, token TEXT UNIQUE, schedule TEXT, answers TEXT DEFAULT '[]')`);
  const ids = results()
    .slice(0, 5)
    .map((r) => r.id);
  db.exec(
    `CREATE TABLE IF NOT EXISTS placements(token TEXT PRIMARY KEY,entries TEXT,places TEXT DEFAULT '[0,0,0,0,0]')`,
  );
  if (process.argv.includes('--places')) {
    const token = randomUUID();
    sql('INSERT INTO placements(token,entries) VALUES(?,?)').run(
      token,
      JSON.stringify(runoffSchedule(ids).slice(10).flat()),
    );
    console.log(token);
    process.exit(0);
  }
  for (const { id } of invitations())
    sql('INSERT OR IGNORE INTO runoff(voter,token,schedule) VALUES(?,?,?)').run(
      id,
      randomUUID(),
      JSON.stringify(runoffSchedule(ids)),
    );
  if (process.argv.includes('--results')) {
    const cards = sql(
      'SELECT name,runoff.schedule,answers FROM runoff JOIN voters ON voters.id=runoff.voter ORDER BY voters.rowid',
    )
      .all()
      .map((row) => ({
        name: row.name,
        schedule: JSON.parse(row.schedule),
        answers: JSON.parse(row.answers),
      }));
    console.log(
      JSON.stringify({
        progress: cards.map((c) => [c.name, c.answers.length]),
        ranking: runoffRanking(cards).map((row) => ({ ...row, id: ids.indexOf(row.id) + 1 })),
      }),
    );
    process.exit(0);
  }
  createServer(handler('runoff', false, true)).listen(port, host);
} else createServer(handler(null)).listen(port, host, () => console.log('http://' + host + ':' + port));

// Use a separate capability URL for the owner's phone. Never expose the control panel.
const lan = process.env.ARENA_LAN;
if (lan && !runoff) {
  if (!/^(?:192\.168\.|10\.|172\.(?:1[6-9]|2[0-9]|3[01])\.)/.test(lan))
    throw Error('Use a private LAN address');
  const keyFile = join(home, 'phone-key');
  if (!existsSync(keyFile)) writeFileSync(keyFile, randomUUID(), { mode: 0o600 });
  const phoneKey = readFileSync(keyFile, 'utf8').trim();
  if (!/^[a-f0-9-]{36}$/.test(phoneKey)) throw Error('Invalid phone key');
  const phoneServer = createServer(handler(phoneKey, true));
  phoneServer.on('error', (e) => console.error('Phone listener:', e.message));
  phoneServer.listen(port, lan);
}
