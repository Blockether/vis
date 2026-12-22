// Pipes carry test setup and simulated camera scans, never the enrollment POSTs.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { fileURLToPath } from 'node:url';
import { chromium, webkit } from 'playwright';
import { build } from 'vite';
import { companionBuildInfo } from './build-info.ts';
import { decode } from './decode-invitation.mjs';

const watchdog = setTimeout(() => { throw new Error('Gateway test timed out'); }, 120_000);
const lines = createInterface({ input: process.stdin })[Symbol.asyncIterator]();
const receive = async () => JSON.parse((await lines.next()).value);
const send = data => process.stdout.write(JSON.stringify(data) + '\n');
const origin = await receive();
assert.match(origin, /^http:\/\/127\.0\.0\.1:[0-9]+\/$/);
const root = fileURLToPath(new URL('../', import.meta.url));
const wasm = readFileSync(new URL('../../../target/wasm32-unknown-unknown/release/examples/browser_join.wasm', import.meta.url));
const decoder = readFileSync(new URL('../node_modules/jsqr/dist/jsQR.js', import.meta.url), 'utf8');
const privateLabel = 'local-only-machine-label';
const entry = `
import { createElement } from 'react';
import { PersonalNotes } from './src/components/PersonalNotes';
import { createRoot } from 'react-dom/client';
import { AddMachine } from './src/components/Machines';
import { connectBrowser } from './src/lib/browser-channel';
import { RemoveMember } from './src/components/RemoveMember';
import { ProjectSharing } from './src/components/ProjectSharing';
import { CouncilNote } from './src/components/CouncilNote';
import { enrollOwner, browserLogin } from './src/lib/browser-join';
import { getActiveUrl, getPrimaryUrl, loadConnections, saveConnections, setActiveUrl, setPrimaryUrl } from './src/lib/storage';
import { HeaderTally, HeaderTitle, NewSessionButton, SectionHeader } from './src/components/SessionNavigator';
window.saved = loadConnections;
window.remember = async connections => {
  await saveConnections(connections);
  await setPrimaryUrl(connections[0].url);
  await setActiveUrl(connections[1].url);
};
window.selection = async () => [await getPrimaryUrl(), await getActiveUrl()];
window.activate = async function([id, epoch, key]) {
  const module = await WebAssembly.compile(await (await fetch('/join.wasm')).arrayBuffer());
  const lease = new AbortController();
  const channel = { gatewayId: new Uint8Array(id), gatewayEpoch: epoch, closed: lease.signal };
  await enrollOwner(module, channel, async args => {
    const response = await fetch('/exchange', {
      method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
      signal: lease.signal, cache: 'no-store',
      headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + key },
      body: JSON.stringify(args),
    });
    if (!response.ok) throw new Error('Rejected');
    const [value, next] = await response.json();
    key = next;
    return value;
  });
};
window.login = async function({ id, epoch, doc, key, owner }) {
  const module = await WebAssembly.compile(await (await fetch('/join.wasm')).arrayBuffer());
  const lease = new AbortController();
  const channel = { gatewayId: new Uint8Array(id), gatewayEpoch: epoch, closed: lease.signal };
  const wrong = channel.gatewayId.slice();
  wrong[0] ^= 1;
  for (const [port, input] of [
    [{ ...channel, gatewayId: wrong }, doc],
    [{ ...channel, gatewayEpoch: epoch + 1 }, doc],
    [{ ...channel, closed: AbortSignal.abort() }, doc],
    [channel, doc.replace('interactive', 'automation')],
    [channel, doc.replace('browser', 'native')],
    [channel, doc.replace('false', 'true')],
    [channel, doc + ' '],
  ]) {
    const denied = await browserLogin(module, port, input).then(() => false, () => true);
    if (!denied) throw new Error('Wrong challenge signed');
  }
  const proof = await browserLogin(module, channel, doc);
  const response = await fetch('/exchange', {
    method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
    signal: lease.signal, cache: 'no-store',
    headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + key },
    body: proof,
  });
  if (!response.ok) throw new Error('Login failed');
  const project = await response.json();
  if (project === true) return null;
  const root = createRoot(document.querySelector('main'));
  function access(data) {
    let token = data.next;
    const requestOnce = async body => {
      const current = token;
      if (!current) throw new Error('Closed');
      token = null;
      const response = await fetch('/exchange', {
        method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
        signal: lease.signal, cache: 'no-store',
        headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + current },
        body: JSON.stringify(body),
      });
      if (!response.ok) throw new Error('Project request failed');
      const reply = await response.json();
      if (body.open || body.ask) {
        token = reply.next;
        delete reply.next;
        if (body.open && Object.keys(reply).sort().join() === 'attachment,delivery,openId,sessions') return reply;
        if (Object.keys(reply).join() !== 'text' || typeof reply.text !== 'string') throw new Error('Invalid attachment');
        return reply.text;
      }
      const { value, next } = reply;
      token = next;
      if (!value) throw new Error('Unavailable');
      return value;
    };
    // The test transport rotates its single ticket with each response.
    // Wait for that response before a quick return to the session list.
    let ready = Promise.resolve();
    const exchange = body => {
      const result = ready.then(() => requestOnce(body));
      ready = result.then(() => undefined, () => undefined);
      return result;
    };
    if (owner && data.member) return { removal: { person: data.member, remove: () => exchange({ remove: true }) } };
    if (owner) return {
      sharing: {
        project: data.management.project,
        person: data.management.person,
        accept: () => exchange({ manage: true }),
        share: () => exchange({ share: true }),
        withdraw: () => exchange({ withdraw: true }),
      },
      check: () => exchange({ check: true }),
      decide: (ticket, session) => exchange({ ticket, session }),
      manage: manageSpace => exchange({ manageSpace }),
      replace: (replace, sessions) => exchange({ replace, sessions }),
      visit: (visit, session) => exchange({ visit, session }),
      open: () => exchange({ open: true }),
      ask: (session, question, delivery, open) => exchange({ ask: { session, question, delivery, open } }),
    };
    const request = (project, action) => exchange({ project, action });
    return {
      personal: data.id,
      discover: async () => (await exchange({ discover: true })).shared,
      council: {
        recipient: data.recipient,
        invite: () => exchange({ invite: true }),
        status: () => exchange({ status: true }),
        review: path => request(data.id, { review: path }),
        cancel: async ticket => {
          if ((await request(data.id, { cancel: ticket })).cancelled !== true) throw new Error('Rejected');
        },
        send: async ticket => {
          if ((await request(data.id, { send: ticket })).sent !== true) throw new Error('Rejected');
        },
      },
      save: async text => (await request(data.id, { save: text })).saved,
      preview: async (project, path) => (await request(project, { preview: path })).text,
    };
  }
  function show(data) {
    if (!['count,id,name,next,sessions', 'count,id,name,next,recipient,sessions', 'count,id,management,name,next,sessions', 'count,id,member,name,next,sessions'].includes(Object.keys(data).sort().join()) || data.name !== 'Personal' ||
        typeof data.id !== 'string' || !data.id || data.id !== project.id ||
        !Array.isArray(data.sessions) || data.sessions.length !== data.count ||
        data.sessions.some(id => typeof id !== 'string' || !id)) throw new Error('Invalid project');
    const create = async () => {
      const token = data.next;
      if (!token) return;
      data.next = null;
      const result = await fetch('/exchange', {
        method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
        signal: lease.signal, cache: 'no-store',
        headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + token },
        body: JSON.stringify({ project: data.id }),
      });
      const updated = result.ok && await result.json();
      if (!updated) {
        window.sessionIds = [];
        root.render(createElement('output', null, 'Session unavailable'));
        return;
      }
      show(updated);
    };
    window.sessionIds = data.sessions;
    const actions = data.next && data.count === (owner ? 3 : 1) && (owner || data.recipient) ? access(data) : null;
    root.render(createElement('div', null, createElement(SectionHeader, { key: data.id },
      createElement(HeaderTitle, { name: data.name }),
      createElement(HeaderTally, { count: data.count, unit: 'session' }),
      data.next && !owner && !actions && createElement(NewSessionButton, { machine: data.name, onPress: create })),
      actions?.removal && createElement(RemoveMember, { access: actions.removal }),
      actions?.sharing && createElement(ProjectSharing, { access: actions.sharing }),
      actions && !actions.removal && createElement(owner ? CouncilNote : PersonalNotes, { access: actions })));
  }
  show(project);
  return project.id;
};
window.mount = async function({ link, id, epoch, expiry, scenario, ticket }) {
  const module = await WebAssembly.compile(await (await fetch('/join.wasm')).arrayBuffer());
  const lease = new AbortController();
  const post = (key, args) => fetch('/exchange', {
    method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
    signal: lease.signal, cache: 'no-store',
    headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + key },
    body: JSON.stringify(args),
  });
  const exchange = async (key, args) => {
    try {
      const response = await post(key, args);
      if (!response.ok) throw new Error('Rejected');
      return await response.json();
    } catch (error) {
      lease.abort();
      throw error;
    }
  };
  async function rejected(key) {
    const response = await post(key, []);
    await response.arrayBuffer();
    return response.status === 403;
  }
  let next;
  const onInvite = (scan, signal) => {
    signal.addEventListener('abort', () => lease.abort(), { once: true });
    return connectBrowser(scan, {
      scan: link, mode: 'person', gatewayId: new Uint8Array(id), gatewayEpoch: epoch,
      expiresAt: expiry, inviter: 'Alice', machine: 'Test', closed: lease.signal,
      active: () => Date.now() < expiry,
      async begin(...args) {
        if (scenario === 'approve' && !await rejected('invalid')) throw new Error('Accepted invalid ticket');
        const [doc, key] = await exchange(ticket, args);
        next = key;
        return doc;
      },
      async apply(...args) {
        if (scenario === 'approve' && !await rejected(ticket)) throw new Error('Accepted spent ticket');
        return exchange(next, scenario === 'bad-proof' ? args.reverse() : args);
      },
    }, module);
  };
  createRoot(document.querySelector('main')).render(createElement(AddMachine, {
    onInvite, onAdd: () => { throw new Error('Unexpected owner pairing'); },
  }));
};`;
const input = root + 'private-entry.jsx';
const info = companionBuildInfo();
const bundle = await build({
  define: {
    __VIS_APP_VERSION__: JSON.stringify(JSON.parse(readFileSync(root + 'package.json', 'utf8')).version),
    __VIS_APP_BUILD_NUMBER__: JSON.stringify(info.buildNumber),
    __VIS_APP_BUILD_COMMIT__: JSON.stringify(info.commit),
  },
  root, configFile: false, logLevel: 'silent', publicDir: false, envFile: false,
  resolve: { alias: { '@': root + 'src' } },
  plugins: [{ name: 'private-test', resolveId: id => id === input ? id : null, load: id => id === input ? entry : null }],
  build: { write: false, rolldownOptions: { input, output: { codeSplitting: false } } },
});
const script = bundle.output.find(item => item.isEntry)?.code;
assert.ok(script);

async function run(engine) {
  const browser = await engine.launch();
  try {
    const context = await browser.newContext({
      serviceWorkers: 'block', isMobile: true, hasTouch: true,
      viewport: engine === webkit ? { width: 375, height: 812 } : { width: 1280, height: 800 },
    });
    const page = await context.newPage();
    const separate = await browser.newContext({ serviceWorkers: 'block' });
    const alice = await separate.newPage();
    const existing = [
      { url: 'https://primary.invalid', label: privateLabel, token: privateLabel + '-one' },
      { url: 'https://current.invalid', label: privateLabel + '-two', token: privateLabel + '-two' },
    ];
    const saved = engine === webkit ? existing : [];
    const checkSaved = async () => {
      assert.deepEqual(await page.evaluate(() => window.saved()), saved);
      assert.deepEqual(await page.evaluate(() => window.selection()), saved.length ? saved.map(c => c.url) : [null, null]);
    };
    const load = async (target = page) => {
      await target.addScriptTag({ content: script, type: 'module' });
      await target.waitForFunction(() => typeof window.saved === 'function');
    };
    const press = locator => locator.tap();
    let denied, dropped;
    page.on('requestfailed', request => { if (request.url() === origin + 'exchange') dropped++; });
    page.on('response', response => { if (response.status() === 403) denied++; });
    let calls;
    let unexpected = false;
    let ownerCalls = 0;
    for (const target of [page, alice]) await target.route('**/*', route => {
      const url = route.request().url();
      if (url === origin) return route.fulfill({ contentType: 'text/html', body: '<!doctype html><meta name="viewport" content="width=device-width"><main></main>' });
      if (url === origin + 'join.wasm') return route.fulfill({ contentType: 'application/wasm', body: wasm });
      if (url === origin + 'exchange' && route.request().method() === 'POST') {
        const request = route.request();
        if (request.postDataBuffer()?.includes(privateLabel) || JSON.stringify(request.headers()).includes(privateLabel)) {
          unexpected = true;
          return route.abort();
        }
        if (target === alice) ownerCalls++;
        else calls++;
        return route.continue();
      }
      unexpected = true;
      return route.abort();
    });
    const activation = await receive();
    await alice.goto(origin);
    await load(alice);
    await alice.evaluate(data => window.activate(data), activation);
    assert.equal(ownerCalls, 2);
    for (const expected of ['disconnect', 'bad-proof', 'bad-receipt', 'lost-reply', 'decline', 'approve', 'new-pair', 'old-approval']) {
      const [name, id, epoch, expiry, link, modules, ticket] = await receive();
      denied = dropped = 0;
      assert.equal(name, expected);
      calls = 0;
      await page.goto(origin);
      if (name === 'new-pair') {
        await page.evaluate(() => new Promise((resolve, reject) => {
          const request = indexedDB.deleteDatabase('vis-browser-identity');
          request.onsuccess = () => resolve();
          request.onerror = request.onblocked = () => reject(new Error('Cannot clear identity'));
        }));
      }
      await page.addScriptTag({ content: decoder });
      await load();
      if (name === 'disconnect' && saved.length) await page.evaluate(data => window.remember(data), saved);
      await checkSaved();
      const scan = await decode(page, modules);
      await page.evaluate(data => window.mount(data), { link, id, epoch, expiry, ticket, scenario: name });
      if (name === 'approve' || name === 'decline') {
        await page.evaluate(bits => {
          const width = Math.sqrt(bits.length);
          const canvas = document.createElement('canvas');
          canvas.width = canvas.height = (width + 8) * 5;
          const ctx = canvas.getContext('2d');
          const paint = () => {
            ctx.fillStyle = 'white';
            ctx.fillRect(0, 0, canvas.width, canvas.height);
            ctx.fillStyle = 'black';
            bits.forEach((dark, i) => {
              if (dark) ctx.fillRect((4 + i % width) * 5, (4 + Math.floor(i / width)) * 5, 5, 5);
            });
          };
          Object.defineProperty(navigator, 'mediaDevices', { value: { getUserMedia: async () => {
            const stream = canvas.captureStream(10);
            window.camera = stream;
            const timer = setInterval(() => stream.active ? paint() : clearInterval(timer), 100);
            paint();
            return stream;
          } } });
        }, modules);
        await press(page.getByRole('button', { name: 'Scan QR' }));
        await page.getByText('Alice', { exact: true }).waitFor();
        assert.equal(await page.evaluate(() => window.camera.active), false);
      } else {
        await page.getByLabel('Pairing link or machine address').fill(scan);
        await press(page.getByRole('button', { name: 'Review invitation' }));
      }
      await checkSaved();
      const join = page.getByRole('button', { name: 'Join' });
      assert.ok(await join.isDisabled());
      assert.equal(calls, 0);
      await press(page.getByRole('checkbox'));
      await press(join);
      const qr = page.getByRole('img', { name: 'Approval QR code' });
      if (['approve', 'decline', 'new-pair', 'old-approval'].includes(name)) {
        await qr.waitFor();
        assert.match(await page.getByRole('status').innerText(), /Waiting for approval/);
        const result = await qr.evaluate(svg => {
          const canvas = document.createElement('canvas');
          canvas.width = canvas.height = 225;
          const ctx = canvas.getContext('2d');
          ctx.fillStyle = 'white';
          ctx.fillRect(0, 0, 225, 225);
          ctx.scale(5, 5);
          ctx.fillStyle = 'black';
          ctx.fill(new Path2D(svg.querySelector('path').getAttribute('d')));
          return window.jsQR(ctx.getImageData(0, 0, 225, 225).data, 225, 225).data;
        });
        assert.ok(!result.includes(privateLabel));
        send(result);
      } else {
        await page.getByRole('alert').waitFor();
        assert.equal(await qr.count(), 0);
        send(null);
      }
      assert.equal(calls, name === 'approve' ? 4 : name === 'disconnect' ? 1 : 2);
      assert.equal(denied, name === 'approve' ? 2 : 0);
      assert.equal(dropped, ['disconnect', 'lost-reply'].includes(name) ? 1 : 0, engine.name() + ':' + name);
      assert.equal(await page.getByText('Personal', { exact: true }).count(), 0);
      if (name === 'approve') {
        let personal, session, ownerProject, ownerSession;
        const loginOwner = async () => {
          const [doc, key, owner] = await receive();
          assert.equal(owner, true);
          await alice.goto(origin);
          await load(alice);
          const project = await alice.evaluate(data => window.login(data), { id, epoch, doc, key, owner });
          await alice.getByText(/^3 sessions$/i).waitFor();
          assert.deepEqual(await alice.evaluate(() => window.saved()), []);
          const sid = await alice.evaluate(() => window.sessionIds);
          assert.equal(new Set(sid).size, 3);
          if (!ownerProject) {
            ownerProject = project;
            ownerSession = sid;
          }
          assert.equal(project, ownerProject);
          assert.deepEqual(sid, ownerSession);
          if (session) {
            const members = alice.getByRole('region', { name: 'Gateway members' });
            const choose = name => members.getByRole('button', { name, exact: true }).click();
            await choose('Remove Bob');
            await choose('Cancel');
            await choose('Remove Bob');
            await choose('Confirm removal');
            await members.getByText('Bob removed', { exact: true }).waitFor();
            await press(page.getByRole('button', { name: 'New session on Personal' }));
            await page.getByText('Session unavailable', { exact: true }).waitFor();
            assert.deepEqual(await page.evaluate(() => window.sessionIds), []);
            assert.equal(await page.getByText('Personal', { exact: true }).count(), 0);
            await alice.getByText(/^3 sessions$/i).waitFor();
          }
          send(true);
        };
        for (let i = 0; i < 4; i++) {
          if (i === 2) await loginOwner();
          const [doc, key] = await receive();
          await page.goto(origin);
          await load();
          const project = await page.evaluate(data => window.login(data), { id, epoch, doc, key });
          await checkSaved();
          if (i < 2) {
            assert.equal(project, null);
          } else {
            await page.getByText('Personal', { exact: true }).waitFor();
            if (i === 2) {
              personal = project;
              await page.getByText(/^0 sessions$/i).waitFor();
              await page.getByRole('button', { name: 'New session on Personal' }).click();
            }
            await page.getByText(/^1 session$/i).waitFor();
            if (i === 2) {
              const notes = page.getByRole('region', { name: 'Personal notes' });
              const save = async text => {
                await notes.getByRole('textbox').fill(text);
                await press(notes.getByRole('button', { name: 'Save note' }));
                await notes.getByText('Note saved', { exact: true }).waitFor();
              };
              const report = notes.getByRole('button', { name: 'Analytics / report.txt' });
              await save('Private draft');
              const discover = notes.getByRole('button', { name: 'Check shared projects' });
              assert.equal(await page.getByText(/Analytics|report.txt/).count(), 0);
              await press(discover);
              await notes.getByText('No shared projects', { exact: true }).waitFor();
              const sharing = alice.getByRole('region', { name: 'Project sharing' });
              const manage = name => sharing.getByRole('button', { name, exact: true }).click();
              await manage('Manage Analytics');
              await manage('Share read-only with Bob');
              await sharing.getByText('Shared read-only with Bob', { exact: true }).waitFor();
              await press(discover);
              await press(report);
              await notes.getByText('42', { exact: true }).waitFor();
              await save('Result 42');
              const council = alice.getByRole('region', { name: 'Council' });
              const openNote = council.getByRole('button', { name: 'Open shared note' });
              for (const accept of [false, true]) {
                assert.equal(await openNote.count(), 0);
                assert.equal(await notes.getByRole('button', { name: 'Review for Alice' }).count(), 0);
                await press(notes.getByRole('button', { name: 'Invite Alice to Council' }));
                await notes.getByText('Invitation sent', { exact: true }).waitFor();
                await council.getByRole('button', { name: 'Check invitations' }).click();
                await council.getByText('Bob', { exact: true }).waitFor();
                const join = council.getByRole('button', { name: 'Join Council' });
                assert.ok(await join.isDisabled());
                if (accept) {
                  await council.getByRole('checkbox', { name: 'Private plans' }).waitFor();
                  await council.getByRole('checkbox', { name: 'Report review' }).click();
                  await council.getByRole('checkbox', { name: 'Weekly plan' }).click();
                  assert.equal(await join.isDisabled(), false);
                }
                assert.equal(await page.getByText(/Private plans|Report review|Weekly plan/).count(), 0);
                await council.getByRole('button', { name: accept ? 'Join Council' : 'Decline' }).click();
                if (accept) await council.getByRole('button', { name: 'Shared Space Report' }).waitFor();
                else await council.getByText('Invitation declined', { exact: true }).waitFor();
                await press(notes.getByRole('button', { name: 'Check invitation' }));
                if (!accept) await notes.getByText('Invitation declined', { exact: true }).waitFor();
              }
              for (const unlink of [true, false]) {
                await council.getByRole('button', { name: 'Manage sessions' }).click();
                for (const name of ['Report review', 'Weekly plan']) {
                  const box = council.getByRole('checkbox', { name });
                  assert.equal(await box.isChecked(), unlink);
                  await box.click();
                }
                assert.equal(await council.getByRole('checkbox', { name: 'Private plans' }).isChecked(), false);
                await council.getByRole('button', { name: 'Save sessions' }).click();
                if (unlink) {
                  await council.getByText('No sessions linked').waitFor();
                  assert.equal(await council.getByRole('button', { name: 'Open Report from session' }).count(), 0);
                } else await council.getByRole('group', { name: 'Weekly plan' }).waitFor();
              }
              await press(notes.getByRole('button', { name: 'Review for Alice' }));
              await notes.getByText('Result 42', { exact: true }).waitFor();
              await press(notes.getByRole('button', { name: 'Cancel' }));
              await press(notes.getByRole('button', { name: 'Review for Alice' }));
              await notes.getByText('Result 42', { exact: true }).waitFor();
              await press(notes.getByRole('button', { name: 'Send to Alice' }));
              await notes.getByText('Sent to Alice', { exact: true }).waitFor();
              assert.equal(await alice.getByText('Result 42', { exact: true }).count(), 0);
              const recent = council.getByRole('button', { name: 'Shared Space Report' });
              const shortcut = council.getByRole('group',{ name: 'Weekly plan' }).getByRole('button', { name: 'Open Report from session' });
              assert.equal(await council.getByRole('button',{name:'Open Report from session'}).count(),2);
              assert.equal(await council.getByText('Private plans').count(),0);
              await recent.click();
              await openNote.waitFor();
              await council.getByRole('button', { name: 'Back to sessions' }).click();
              await shortcut.click();
              await openNote.click();
              await council.getByRole('button', { name: /^Open result-.*\.txt$/ }).click();
              await alice.getByText('Result 42', { exact: true }).waitFor();
              await alice.getByRole('button', { name: /^Close result-.*\.txt$/ }).click();
              const attach = council.getByRole('button', { name: 'Attach to Report review', exact: true });
              const ask = council.getByRole('button', { name: 'Send to agent', exact: true });
              await attach.click();
              assert.equal(await ask.isEnabled(), false);
              const editor = council.getByRole('textbox', { name: 'Message to agent' });
              await editor.fill('Summarize the result.');
              const back = council.getByRole('button', { name: 'Back to note' });
              await back.click();
              assert.equal(await council.getByRole('button',{ name: 'Attach to Private plans' }).count(),0);
              await council.getByRole('button',{ name: 'Attach to Weekly plan' }).click();
              assert.equal(await editor.inputValue(), '');
              await editor.fill('What is the result?');
              assert.equal(await council.getByLabel('Agent reply').count(), 0);
              await ask.click();
              await council.getByText('The result is 42.', { exact: true }).waitFor();
              assert.equal(await ask.count(), 0);
              await back.click();
              await council.getByRole('button', { name: 'Resume Report review' }).click();
              assert.equal(await editor.inputValue(), 'Summarize the result.');
              assert.equal(await council.getByLabel('Agent reply').count(), 0);
              await ask.click();
              await council.getByText('Summary: 42.', { exact: true }).waitFor();
              assert.equal(await page.getByText(/The result is 42|Summary: 42|Summarize the result/).count(), 0);
              await council.getByRole('button', { name: 'Back to sessions' }).click();
              await recent.click();
              await council.getByText('Space unavailable').waitFor();
              assert.equal(await shortcut.count(), 0);
              assert.equal(await recent.count(), 0);
              await manage('Stop sharing with Bob');
              await manage('Cancel');
              await manage('Stop sharing with Bob');
              await manage('Confirm stop sharing');
              await sharing.getByText('Stopped sharing with Bob', { exact: true }).waitFor();
              await press(report);
              await notes.getByText('Project unavailable', { exact: true }).waitFor();
              assert.equal(await report.count(), 0);
              await press(discover);
              await notes.getByText('No shared projects', { exact: true }).waitFor();
              assert.equal(await page.getByText(/Analytics|report.txt/).count(), 0);
              await press(notes.getByRole('button', { name: 'Open saved note' }));
              await notes.getByText('Result 42', { exact: true }).waitFor();
              await save('Still private');
              assert.notEqual(personal, ownerProject);
              assert.equal(await council.getByText('Result 42', { exact: true }).count(), 0);
              assert.equal(await alice.getByText(/Still private|Private draft|report.txt/).count(), 0);
            }
            const ids = await page.evaluate(() => window.sessionIds);
            assert.equal(ids.length, 1);
            if (i === 2) session = ids[0];
            assert.equal(ids[0], session);
            assert.equal(project, personal);
            send(true);
          }
        }
        await loginOwner();
        assert.ok(!ownerSession.includes(session));
        assert.equal(ownerCalls, 22);
        assert.equal(calls, 27);
      }
      await checkSaved();
      assert.equal(unexpected, false);
    }
  } finally {
    await browser.close();
  }
}
for (const engine of [chromium, webkit]) await run(engine);
clearTimeout(watchdog);
