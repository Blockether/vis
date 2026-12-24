// From the workspace root with Rust 1.101.0, the WASM target and Companion Playwright:
// OPENSSL=/absolute/path/to/openssl KAT=/trusted/cryptoverify-01/kat node tests/crypto_interop.mjs
// KAT is the approved offline CRYPTOVERIFY-01 pilot, not a workspace dependency.
// This is an explicit local gate. Missing fixtures, providers or engines fail the run.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';

const { chromium, webkit } = createRequire(new URL('../apps/vis-companion/package.json', import.meta.url))('playwright');
const kat = resolve(process.env.KAT);
const openssl = resolve(process.env.OPENSSL);
const hex = text => Buffer.from(text, 'hex');
const sha = bytes => createHash('sha256').update(bytes).digest('hex');
const wasmTarget = 'wasm32-unknown-unknown';

function command(bin, args, options = {}) {
  const result = spawnSync(bin, args, { timeout: 180000, maxBuffer: 8 << 20, ...options });
  if (result.error) throw result.error;
  assert.equal(result.status, 0, `${bin}: ${result.stderr}`);
  return result.stdout;
}

// Resolve exact artifacts from Cargo rather than globbing a shared target directory.
function build(wasm, output) {
  const paths = new Set();
  function library(name, args) {
    const log = command('cargo', ['build', '--frozen', '--lib', '--release', '--message-format=json',
      '--target-dir', resolve('target'), ...(wasm ? ['--target', wasmTarget] : []), ...args], {
      env: { ...process.env, CARGO_PROFILE_RELEASE_LTO: 'false' },
    });
    const files = log.toString().trim().split('\n').map(line => JSON.parse(line))
      .filter(row => row.reason === 'compiler-artifact');
    for (const row of files) for (const path of row.filenames) paths.add(dirname(path));
    const lib = files.find(row => row.target.name === name).filenames.find(path => path.endsWith('.rlib'));
    return ['--extern', `${name}=${lib}`];
  }
  const vis = library('vis_crypto', ['-p', 'vis-crypto']);
  const kem = library('ml_kem', ['--manifest-path', join(kat, 'Cargo.toml')]);
  const target = wasm ? ['--target', wasmTarget, '--crate-type=cdylib'] : [];
  if (wasm && process.env.WASM_SYSROOT) target.push('--sysroot', process.env.WASM_SYSROOT);
  command('rustc', ['--edition=2024', '-Dwarnings', '-O', '-Cpanic=abort', ...target, ...vis, ...kem,
    ...Array.from(paths, dir => `-Ldependency=${dir}`), 'tests/crypto_interop.rs', '-o', output]);
}

function reference(dir) {
  const opts = { cwd: dir, env: { HOME: dir, OPENSSL_CONF: '/dev/null' }, timeout: 10000 };
  const cli = (args, input) => command(openssl, args, { ...opts, input });
  assert.match(cli(['version']).toString(), /^OpenSSL 3\.5\.10 /);
  const save = (name, data) => writeFileSync(join(dir, name), data, { mode: 0o600 });
  const digest = data => cli(['dgst', '-sha256', '-binary'], data);
  // PKCS#8 seed-only encodings of the public test seeds in the Rust probe.
  const keys = [
    ['ML-DSA-65', '3034020100300b060960864801650304031204228020', 1952, 3309],
    ['Ed25519', '302e020100300506032b657004220420', 32, 64],
  ].map(([alg, prefix, length, size], i) => {
    const key = `${i}.der`;
    save(key, Buffer.concat([hex(prefix), Buffer.alloc(32, i + 1)]));
    const spki = cli(['pkey', '-inform', 'DER', '-in', key, '-pubout', '-outform', 'DER']);
    const raw = spki.subarray(-length);
    assert.equal(raw.length, length);
    save(`pub-${key}`, spki);
    const fp = digest(Buffer.concat([Buffer.from(`vis:key-fingerprint\0${alg}\0`), raw]));
    return { key, raw, fp, alg, size };
  });
  // Independent expected bytes for this bounded ASCII object only, not a JCS implementation.
  const doc = Buffer.from('{"a":[true,"vis"],"z":2}');
  const id = digest(Buffer.concat([Buffer.from('vis:identity:genesis\0'), doc]));
  const meta = Buffer.concat([id, ...keys.map(k => k.fp), doc]);
  const kid = digest(Buffer.concat([Buffer.from('vis:jws:ML-DSA-65+Ed25519\0'), id,
    hex('0000000000000001'), ...keys.map(k => k.raw)])).toString('base64url');
  const payload = doc.toString('base64url');
  const signatures = keys.map(({ alg, key, size }) => {
    const header = Buffer.from(JSON.stringify({ alg, kid, typ: 'vis-grant+jws' })).toString('base64url');
    save('input', `${header}.${payload}`);
    const sig = cli(['pkeyutl', '-sign', '-rawin', '-inkey', key, '-keyform', 'DER', '-in', 'input']);
    assert.equal(sig.length, size);
    return { protected: header, signature: sig.toString('base64url') };
  });
  // Only for synthetic envelopes assembled here. Both CLI verdicts must succeed.
  function verify(wire, changed) {
    const env = JSON.parse(wire);
    if (env.payload !== payload || env.signatures.length !== 2) return false;
    const results = keys.map(({ key, size }, i) => {
      const entry = env.signatures[i];
      assert.equal(entry.protected, signatures[i].protected);
      const sig = Buffer.from(entry.signature, 'base64url');
      assert.equal(sig.length, size);
      if (sig.toString('base64url') !== entry.signature) return false;
      save('sig', sig);
      save('input', `${entry.protected}.${payload}`);
      const r = spawnSync(openssl, ['pkeyutl', '-verify', '-pubin', '-rawin', '-inkey', `pub-${key}`,
        '-keyform', 'DER', '-in', 'input', '-sigfile', 'sig'], opts);
      assert.ok(r.status === 0 || r.status === 1, String(r.stderr));
      if (r.status === 1) assert.match(r.stdout.toString(), /Signature Verification Failure/);
      return r.status === 0;
    });
    assert.deepEqual(results, [changed !== 0, changed !== 1]);
    return results.every(Boolean);
  }
  const vectors = readFileSync('tests/fixtures/pq/vectors.json');
  assert.equal(sha(vectors), '0feebb7df8b9ede73c1f342835d7671679b8a0db6a796163f2a79542a8b39234');
  const cases = JSON.parse(vectors)['ML-KEM-encapDecap'];
  const kem = ['5/86', '5/87'].map(name => {
    const { prompt, expectedResults } = cases[name];
    const key = hex(prompt.dk);
    const ct = hex(prompt.c);
    save('kem.der', Buffer.concat([hex('30820978020100300b06096086480165030404020482096404820960'), key]));
    const secret = cli(['pkeyutl', '-decap', '-inkey', 'kem.der', '-keyform', 'DER'], ct);
    assert.deepEqual(secret, hex(expectedResults.k));
    return [Buffer.concat([key, ct]), secret];
  });
  // Use the last public ACVP key pair, but fresh coins from each run.
  const pub = cli(['pkey', '-inform', 'DER', '-in', 'kem.der', '-pubout', '-outform', 'DER']);
  save('ek.der', pub);
  const fresh = cli(['pkeyutl', '-encap', '-pubin', '-inkey', 'ek.der', '-keyform', 'DER', '-secret', 'shared']);
  assert.equal(fresh.length, 1088);
  const shared = readFileSync(join(dir, 'shared'));
  assert.equal(shared.length, 32);
  kem.push([Buffer.concat([hex(cases['5/87'].prompt.dk), fresh]), shared]);
  async function exchange(run) {
    const request = Buffer.concat([pub.subarray(-1184), cli(['rand', '32'])]);
    const response = await run(4, request);
    assert.equal(response.length, 1120);
    const actual = cli(['pkeyutl', '-decap', '-inkey', 'kem.der', '-keyform', 'DER'], response.subarray(0, 1088));
    assert.deepEqual(actual, response.subarray(1088));
  }
  return { meta, wire: Buffer.from(JSON.stringify({ payload, signatures })), verify, kem, exchange };
}

async function browserProbe(engine, moduleBytes, browsers) {
  const browser = await engine.launch();
  browsers.push(browser);
  console.log(engine.name(), browser.version());
  const page = await browser.newPage({ offline: true, serviceWorkers: 'block' });
  await page.evaluate(async data => {
    const instance = await WebAssembly.instantiate(Uint8Array.from(data), { probe: {
      read(ptr, len) { new Uint8Array(instance.instance.exports.memory.buffer, ptr, len).set(globalThis.input); },
      write(ptr, len) { globalThis.output = Array.from(new Uint8Array(instance.instance.exports.memory.buffer, ptr, len)); },
    } });
    globalThis.run = instance.instance.exports.run;
  }, Array.from(moduleBytes));
  return async (op, bytes = []) => Buffer.from(await page.evaluate(([op, data]) => {
    globalThis.input = data;
    globalThis.output = null;
    globalThis.run(op, data.length);
    return globalThis.output;
  }, [op, Array.from(bytes)]));
}

function variants(wire) {
  const cases = [[wire, true]];
  for (const index of [0, 1]) {
    const env = JSON.parse(wire);
    const entry = env.signatures[index];
    const sig = Buffer.from(entry.signature, 'base64url');
    entry.signature += '=';
    cases.push([Buffer.from(JSON.stringify(env)), false, index]);
    sig[0] ^= 1;
    entry.signature = sig.toString('base64url');
    cases.push([Buffer.from(JSON.stringify(env)), false, index]);
    env.signatures.splice(index, 1);
    cases.push([Buffer.from(JSON.stringify(env)), false]);
  }
  return cases;
}

async function check(dir, browsers) {
  assert.equal(sha(readFileSync(join(kat, 'Cargo.toml'))), '7bb07620641711a339891bfddc04acb523e72abec56a5a0d687cd41d23a7542a');
  assert.equal(sha(readFileSync(join(kat, 'Cargo.lock'))), 'c102ba1b361c7de7b4d36f7f026c5bd5c05acb9db4d1d2c909c773de84018257');
  assert.equal(sha(readFileSync(join(kat, 'src/lib.rs'))), 'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855');
  const ref = reference(dir);
  const native = join(dir, 'native');
  const wasm = join(dir, 'probe.wasm');
  build(false, native);
  build(true, wasm);
  const probes = { Rust: (op, input) => command(native, [String(op)], { input }) };
  for (const engine of [chromium, webkit]) {
    probes[engine.name()] = await browserProbe(engine, readFileSync(wasm), browsers);
  }
  const wires = { OpenSSL: ref.wire };
  for (const [name, run] of Object.entries(probes)) {
    assert.deepEqual(await run(0), ref.meta, `${name}: ID, fingerprints or canonical bytes`);
    wires[name] = await run(1);
    await ref.exchange(run);
    for (const [input, expected] of ref.kem) {
      assert.deepEqual(await run(3, input), expected, `${name}: ML-KEM-768`);
      assert.equal((await run(3, input.subarray(0, -1))).length, 0);
    }
  }
  for (const [issuer, wire] of Object.entries(wires)) {
    for (const [bytes, valid, changed] of variants(wire)) {
      assert.equal(ref.verify(bytes, changed), valid, `${issuer} -> OpenSSL`);
      for (const [name, run] of Object.entries(probes)) {
        assert.deepEqual(await run(2, bytes), Buffer.from([Number(valid)]), `${issuer} -> ${name}`);
      }
    }
  }
  console.log('Rust, Chromium WASM, WebKit WASM, OpenSSL: 16 hybrid pairs, 96 negatives, metadata, two ML-KEM vectors and six exchange directions passed');
}

const dir = mkdtempSync(join(tmpdir(), 'vis-interop-'));
const browsers = [];
try {
  await check(dir, browsers);
} finally {
  rmSync(dir, { recursive: true, force: true });
  await Promise.all(browsers.map(browser => browser.close()));
}
