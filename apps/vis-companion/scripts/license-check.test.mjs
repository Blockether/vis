import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { approvedFont, checkFonts, fonts } from './license-font.mjs';
import { readFileSync, mkdtempSync, mkdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { onTestFinished, test } from 'vitest';
import { checkAndroid, checkCargo, checkNpm, checkPake, checkSwift, checkWeb, digest, permitted, pomLicense } from './license-check.mjs';
import { PAKE_VERSION } from './desktop-package.mjs';

const pkg = (license, fields = {}) => ({ version: '1.0.0', license, resolved: 'https://registry.npmjs.org/pkg/-/pkg-1.0.0.tgz', integrity: 'sha512-YQ==', ...fields });

test('covers every Fontsource dependency in the distribution notices', () => {
  const { dependencies } = JSON.parse(readFileSync(join(import.meta.dirname, '..', 'package.json')));
  for (const name of Object.keys(dependencies).filter(name => /^@fontsource(-variable)?\//.test(name))) {
    assert.ok(Object.hasOwn(fonts, `node_modules/${name}`), name);
  }
});

test('accepts only the WOFF2 fonts of KaTeX and requires the notice', () => {
  const { root, write } = fixture();
  const [font, old] = ['KaTeX_Main-Regular.woff2', 'KaTeX_Main-Regular.ttf'];
  for (const file of [font, old]) {
    writeFileSync(join(root, file), readFileSync(join(import.meta.dirname, '..', 'node_modules/katex/dist/fonts', file)));
  }
  write('export.html', '');
  assert.deepEqual(checkFonts(root, [font]), []);
  assert.deepEqual(checkFonts(root, [old]), [`${old}: unapproved font bytes`]);
  assert.match(checkFonts(root, ['export.html']).join(' '), /missing KaTeX notice/);
});

test.each(Object.keys(fonts))('binds %s to the registry package and shipped bytes', (font) => {
  const app = join(import.meta.dirname, '..');
  const entry = JSON.parse(readFileSync(join(app, 'package-lock.json'))).packages[font];
  assert.equal(permitted('OFL-1.1'), false);
  assert.ok(approvedFont(app, font, entry));
  for (const field of ['integrity', 'version', 'resolved', 'license']) {
    assert.equal(approvedFont(app, font, { ...entry, [field]: 'changed' }), false);
  }
  const { root, write } = fixture();
  write('export.html', '<style>url(data:font/woff2;base64,YQ==)</style>');
  write('modified.woff2', 'modified');
  const inputs = checkWeb(app, root, { [font]: entry }, [{
    modules: [join(app, font, 'unexpected.js')], files: {},
  }]);
  assert.match(inputs.join(' '), /unapproved font input/);
  const issues = checkFonts(root, ['export.html', 'modified.woff2']);
  assert.equal(issues.filter((issue) => issue.includes('unapproved font bytes')).length, 2);
  for (const { label } of Object.values(fonts)) {
    assert.ok(issues.includes(`export.html: missing ${label} notice`));
  }
});

function fixture() {
  const root = mkdtempSync(join(tmpdir(), 'vis-licenses-'));
  onTestFinished(() => rmSync(root, { recursive: true, force: true }));
  const write = (name, value) => {
    mkdirSync(join(root, name, '..'), { recursive: true });
    writeFileSync(join(root, name), typeof value === 'string' ? value : JSON.stringify(value));
  };
  return { root, write };
}

test('license alternatives do not waive conditions or admit malformed expressions', () => {
  assert.equal(permitted('(MIT OR GPL-3.0-only) AND BSD-3-Clause'), true);
  for (const license of ['MIT AND (GPL-3.0-only OR GPL-2.0-only)', 'MIT WITH invented-exception', 'MIT OR', 'MIT/GPL-2.0']) {
    assert.equal(permitted(license), false, license);
  }
});

test('npm examines nested and platform-specific entries, and treats native runtimes as shipped', () => {
  const { root, write } = fixture();
  const packages = {
    '': { dependencies: { a: '1.0.0' } },
    'node_modules/a': pkg('MIT', { dependencies: { omitted: '1.0.0' } }),
    'node_modules/a/node_modules/b': pkg(undefined, { optional: true, os: ['linux'] }),
    'node_modules/@capacitor/android': pkg('GPL-3.0-only', { dev: true }),
    'node_modules/separate-tool': pkg('GPL-3.0-only', { dev: true }),
  };
  write('package.json', packages['']);
  write('package-lock.json', { lockfileVersion: 3, packages });
  const { issues } = checkNpm(root);
  assert.equal(issues.length, 3);
  assert.match(issues.join('\n'), /dependency omitted is absent from the npm lock/);
  assert.match(issues.join('\n'), /node_modules\/a\/node_modules\/b.*missing/);
  assert.match(issues.join('\n'), /capacitor\/android.*not permitted/);
});

test('web checks bytes and the license of dev-marked modules actually shipped', () => {
  const { root, write } = fixture();
  write('out/index.html', 'html');
  write('public/new.svg', 'svg');
  write('out/new.svg', 'svg');
  write('out/extra.wasm', 'unrecorded');
  write('node_modules/dev/package.json', pkg('GPL-3.0-only', { name: 'dev' }));
  const packages = { 'node_modules/dev': pkg('GPL-3.0-only', { dev: true }) };
  const issues = checkWeb(root, join(root, 'out'), packages, [{ modules: ['app:node_modules/dev/index.js'], files: { 'index.html': 'stale' } }]);
  assert.match(issues.join('\n'), /dev.*not permitted/);
  assert.match(issues.join('\n'), /index.html.*digest/);
  assert.match(issues.join('\n'), /extra.wasm.*unaccounted/);
  assert.match(issues.join('\n'), /public\/new.svg.*missing license/);
  assert.doesNotMatch(issues.join('\n'), /new.svg.*unaccounted/);
});

test('Android graph never ignores a missing license on a transitive component', () => {
  const issues = checkAndroid({ modules: [{ id: 'vendor:plugin:1', licenses: [{ name: 'Apache-2.0' }] }, { id: 'vendor:child:1', licenses: [] }], projects: [], artifacts: [] }, '', {});
  assert.match(issues.join('\n'), /vendor:child:1.*missing/);
});

test('Android reads a vague POM license only for the exact group, name and URL', () => {
  const known = [
    ['io.ionic.libs:ioncamera-android:1', 'License', 'https://github.com/ionic-team/ion-android-camera/blob/main/docs/LICENSE', 'MIT'],
    ['androidx.camera:camera-core:1', 'BSD License', 'https://chromium.googlesource.com/libyuv/libyuv/+/refs/heads/main/README.chromium', 'BSD-3-Clause'],
  ];
  for (const [id, name, url, license] of known) {
    assert.equal(pomLicense(id, [{ name, url }]), license);
    assert.equal(permitted(pomLicense(id.replace(':', '.other:'), [{ name, url }])), false);
    assert.equal(permitted(pomLicense(id, [{ name: `${name} 2`, url }])), false);
    assert.equal(permitted(pomLicense(id, [{ name, url: `${url}2` }])), false);
    assert.equal(permitted(pomLicense(id, [{ name }])), false);
  }
});

test('Android admits proprietary terms only for the exact accepted file', () => {
  const { root, write } = fixture();
  const name = 'google.aar';
  const path = join(root, name);
  write(name, 'fixture artifact');
  const sha256 = digest(path);
  const id = 'g:google:1';
  const terms = 'https://example.com/terms';
  const entry = { file: name, sha256, terms, acceptedAt: '2026-12-23' };
  const check = (accepted, { version = id, url = terms, embedded = {} } = {}) => checkAndroid({
    modules: [{ id: version, licenses: [{ name: 'Vendor Terms', url }] }],
    projects: [], artifacts: [{ id: version, name, path, sha256, embedded }],
  }, root, {}, {}, accepted).join('\n');
  assert.equal(check({ [id]: entry }), '');
  assert.match(check({}), /not permitted.*Vendor Terms/);
  for (const change of [{ file: 'other.aar' }, { sha256: 'a'.repeat(64) }, { terms: `${terms}2` }, { acceptedAt: undefined }]) {
    const issues = check({ [id]: { ...entry, ...change } });
    assert.match(issues, /g:google:1: license not permitted/);
    assert.match(issues, /g:google:1: accepted terms do not match/);
  }
  const updated = check({ [id]: entry }, { version: 'g:google:2' });
  assert.match(updated, /g:google:2: license not permitted/);
  assert.match(updated, /g:google:1: accepted terms do not match/);
  assert.match(check({ [id]: entry }, { url: `${terms}2` }), /license not permitted/);
  assert.match(check({ [id]: entry, 'g:unused:1': entry }), /^g:unused:1: accepted terms do not match/);
  assert.match(check({ [id]: entry }, { embedded: { 'jni/x.so': 'b'.repeat(64) } }), /x\.so: missing digest-bound/);
});

test('Android accepts a module without a file only when its metadata explains it', () => {
  const { root, write } = fixture();
  write('real.jar', 'fixture artifact');
  const path = join(root, 'real.jar');
  const sha256 = digest(path);
  const licenses = [{ name: 'Apache-2.0' }];
  const check = (fields) => checkAndroid({
    modules: [{ id: 'g:real:1', licenses }, { id: 'g:empty:1', licenses }, { id: 'g:root:1', licenses, ...fields }],
    projects: [], artifacts: [{ id: 'g:real:1', name: 'real.jar', path, sha256, embedded: {} }],
  }, root, {}, { 'g:real:1': { 'real.jar': { sha256, license: 'Apache-2.0' } } }).filter((issue) => issue.startsWith('g:root:1'));
  for (const fields of [{ redirects: ['g:real:1'] }, { pomOnly: true }, { platform: true }]) assert.deepEqual(check(fields), []);
  for (const fields of [{}, { redirects: [] }, { redirects: ['g:root:1'] }, { redirects: ['g:absent:1'] }, { redirects: ['g:real:1', 'g:empty:1'] }, { pomOnly: false }]) {
    assert.deepEqual(check(fields), ['g:root:1: missing resolved Android artifact']);
  }
});

test('Android binds each Capacitor project to the npm lock', () => {
  const { root, write } = fixture();
  const name = 'node_modules/@capacitor/app';
  write(`${name}/package.json`, pkg('MIT', { name: '@capacitor/app' }));
  write(`${name}/android/build.gradle`, '');
  write(`${name}/android/build/output.jar`, 'Gradle output');
  const project = { id: ':capacitor-app', dir: join(root, name, 'android') };
  const lock = pkg('MIT');
  const item = { package: name, integrity: lock.integrity, license: 'MIT' };
  const check = (evidence = item, entry = lock, projects = [project]) => checkAndroid(
    { modules: [{ id: 'g:bom:1', platform: true, licenses: [{ name: 'MIT' }] }], projects, artifacts: [] },
    root, { [name]: entry }, evidence ? { ':capacitor-app': evidence } : {},
  ).join('\n');
  assert.equal(check(), '');
  for (const evidence of [null, { ...item, integrity: 'sha512-Yg==' }, { ...item, license: 'ISC' }, { ...item, package: 'node_modules/@capacitor/share' }]) {
    assert.match(check(evidence), /missing npm-integrity-bound/);
  }
  assert.match(check(item, { ...lock, integrity: 'sha512-Yg==' }), /missing npm-integrity-bound/);
  assert.match(check(item, lock, [{ ...project, dir: join(root, 'android/other') }]), /unknown Android project/);
  write(`${name}/android/libs/vendor.jar`, 'prebuilt');
  assert.match(check(), /libs\/vendor\.jar: prebuilt library/);
});

test('Swift checks all resolved pins, not just direct plugins', () => {
  const { root } = fixture();
  const pin = (identity) => ({ identity, kind: 'remoteSourceControl', location: `https://example.com/${identity}`, state: { revision: 'a'.repeat(40) } });
  const issues = checkSwift({ version: 3, pins: [pin('plugin'), pin('child')] }, {}, root);
  assert.match(issues.join('\n'), /child.*missing/);
});

test('Pake must match the packaging pin and include licenses for npm transitives', () => {
  const { root, write } = fixture();
  write('node_modules/pake-cli/package.json', { name: 'pake-cli', version: '0.0.0', license: 'MIT' });
  write('node_modules/pake-cli/node_modules/missing/package.json', { name: 'missing', version: '1.0.0' });
  const issues = checkPake(root);
  assert.match(issues.join('\n'), /Pake: missing npm v3 lock/);
  assert.match(issues.join('\n'), /pake-cli.*version/);
  assert.match(issues.join('\n'), /missing.*missing license/);
});

test('desktop Rust checks the resolved graph, including transitive native plugins', () => {
  const edge = (pkg, kind = null) => ({ pkg, dep_kinds: [{ kind }] });
  const nodes = [
    { id: 'pake', deps: [edge('tauri'), edge('tool', 'build'), edge('macro'), edge('missing-tool', 'build')] },
    { id: 'tauri', deps: [edge('plugin-child')] },
    ...['plugin-child', 'tool', 'macro', 'missing-tool'].map((id) => ({ id, deps: [] })),
  ];
  const pkg = (id, license, kind = 'lib') => ({ id, license, targets: [{ kind: [kind] }] });
  const packages = [pkg('pake', 'MIT'), pkg('tauri', 'Apache-2.0'), pkg('plugin-child'), pkg('tool', 'GPL-3.0-only'), pkg('macro', 'GPL-3.0-only', 'proc-macro'), pkg('missing-tool')];
  assert.deepEqual(checkCargo({ resolve: { root: 'pake', nodes }, packages }), [
    'plugin-child: missing license metadata',
    'missing-tool: missing license metadata for build tool',
  ]);
  nodes[1].deps.push(edge('tool'));
  assert.match(checkCargo({ resolve: { root: 'pake', nodes }, packages }).join('\n'), /tool: license not permitted/);
});

test('desktop Rust reads the old Cargo slash as OR and admits only the reviewed exceptions', () => {
  const registry = 'registry+https://github.com/rust-lang/crates.io-index';
  const crate = (name, version, license, source = registry) => ({ id: `${name}@${version}`, name, version, license, source, targets: [{ kind: ['lib'] }] });
  const graph = (root, crates) => ({
    resolve: { root: root.id, nodes: [{ id: root.id, deps: crates.map(({ id }) => ({ pkg: id, dep_kinds: [{ kind: null }] })) }, ...crates.map(({ id }) => ({ id, deps: [] }))] },
    packages: [root, ...crates],
  });
  const pake = crate('pake', PAKE_VERSION, 'GPL-3.0-or-later', null);
  const allowed = [
    crate('bitflags', '1.3.2', 'MIT/Apache-2.0'),
    crate('fnv', '1.0.7', 'Apache-2.0 / MIT'),
    crate('walkdir', '2.5.0', 'Unlicense/MIT'),
    crate('option-ext', '0.2.0', 'MPL-2.0'),
    crate('selectors', '0.24.0', 'MPL-2.0'),
  ];
  assert.deepEqual(checkCargo(graph(pake, allowed)), []);
  const refused = [
    crate('copyleft', '1.0.0', 'GPL-3.0-only/GPL-2.0-only'),
    crate('option-ext', '0.2.1', 'MPL-2.0'),
    crate('selectors', '0.24.0', 'MPL-2.0', 'git+https://example.invalid/selectors'),
    crate('cssparser', '0.29.6', 'MPL-2.0 OR GPL-3.0-only'),
    { ...crate('pake', PAKE_VERSION, 'GPL-3.0-or-later'), id: `registry#pake@${PAKE_VERSION}` },
  ];
  assert.deepEqual(checkCargo(graph(pake, refused)).map((issue) => issue.split(':')[0]), refused.map(({ id }) => id));
  assert.match(checkCargo(graph({ ...pake, version: '0.0.1', id: 'pake@0.0.1' }, [])).join('\n'), /pake@0\.0\.1: license not permitted/);
});


test('npm rejects a missing platform optional and a peer installed below its consumer', () => {
  const { root, write } = fixture();
  const packages = {
    '': { dependencies: { plugin: '1.0.0' } },
    'node_modules/plugin': pkg('MIT', {
      optionalDependencies: { 'binary-linux-arm64': '1.0.0', 'binary-win32-x64': '1.0.0' },
      peerDependencies: { peer: '1.0.0', optionalPeer: '1.0.0' },
      peerDependenciesMeta: { optionalPeer: { optional: true } },
    }),
    'node_modules/plugin/node_modules/peer': pkg('MIT'),
    'node_modules/binary-win32-x64': pkg('MIT', { optional: true, os: ['win32'], cpu: ['x64'] }),
  };
  write('package.json', packages['']);
  write('package-lock.json', { lockfileVersion: 3, packages });
  assert.deepEqual(checkNpm(root).issues, [
    'node_modules/plugin: optionalDependencies binary-linux-arm64 is absent from the npm lock',
    'node_modules/plugin: peerDependencies peer is absent from the npm lock',
  ]);
});

test('web recognizes only the shared plugin theme and network inputs', () => {
  const { root, write } = fixture();
  write('package-lock.json', {});
  mkdirSync(join(root, 'out'));
  mkdirSync(join(root, 'public'), { recursive: true });
  const other = 'app:../../plugins/sdk/other.ts';
  const modules = ['app:../../plugins/sdk/theme.ts', 'app:../../plugins/sdk/theme.generated.ts', 'app:../../plugins/sdk/network.ts', other];
  const record = { modules, files: {}, npmLockSha256: digest(join(root, 'package-lock.json')) };
  assert.deepEqual(checkWeb(root, join(root, 'out'), {}, [record]), [`${other}: unknown web input provenance`]);
});

test('web refuses a substitution at a known public path even if both copies match', () => {
  const { root, write } = fixture();
  write('public/sw.js', 'replacement');
  write('out/sw.js', 'replacement');
  const issues = checkWeb(root, join(root, 'out'), {}, [{ modules: [], files: {} }]);
  assert.match(issues.join('\n'), /public\/sw.js: digest does not match license evidence/);
  assert.match(issues.join('\n'), /Missing web input module evidence/);
  assert.match(issues.join('\n'), /Web evidence does not match the npm lock digest/);
});

test('Android needs separate digest-bound licenses for embedded libraries, not just the POM', () => {
  const { root, write } = fixture();
  const id = 'vendor:plugin:1';
  const name = 'plugin.aar';
  const path = join(root, name);
  write(name, 'fixture artifact');
  const sha256 = digest(path);
  const hashes = { 'libs/vendor.jar': 'a'.repeat(64), 'jni/arm64-v8a/libvendor.so': 'b'.repeat(64) };
  const graph = { modules: [{ id, licenses: [{ name: 'Apache-2.0' }] }], projects: [], artifacts: [{ id, name, path, sha256, embedded: hashes }] };
  const evidence = { [id]: { [name]: { sha256, license: 'Apache-2.0', embedded: {} } } };
  const check = () => checkAndroid(graph, root, {}, evidence);
  assert.equal(check().filter((issue) => issue.includes('missing digest-bound')).length, 2);
  for (const [member, hash] of Object.entries(hashes)) evidence[id][name].embedded[member] = { sha256: hash, license: 'MIT' };
  assert.deepEqual(check(), []);
  write(name, 'replacement');
  assert.match(check().join('\n'), /artifact changed/);
});

test('Swift rejects a dirty checkout even when HEAD and LICENSE both match', () => {
  const { root, write } = fixture();
  const dir = join(root, 'plugin');
  const git = (...args) => execFileSync('git', args, { cwd: dir, encoding: 'utf8' }).trim();
  write('plugin/LICENSE', 'MIT license fixture');
  write('plugin/source.swift', 'original');
  git('init', '-q');
  git('add', '.');
  git('-c', 'user.name=Vis', '-c', 'user.email=vis@example.invalid', '-c', 'commit.gpgsign=false', 'commit', '-qm', 'fixture');
  const revision = git('rev-parse', 'HEAD');
  const location = 'https://example.com/plugin';
  write('plugin/source.swift', 'modified');
  const pin = { identity: 'plugin', kind: 'remoteSourceControl', location, state: { revision } };
  const item = { location, revision, file: 'LICENSE', sha256: digest(join(dir, 'LICENSE')), license: 'MIT' };
  const check = () => checkSwift({ version: 3, pins: [pin] }, { plugin: item }, root).join('\n');
  assert.match(check(), /modified or extra inputs/);
  git('update-index', '--assume-unchanged', 'source.swift');
  assert.match(check(), /modified or extra inputs/);
});

test('Pake npm CLI dependencies use the tool profile, not the distribution allowlist', () => {
  const { root, write } = fixture();
  const pake = pkg('MIT', { name: 'pake-cli', version: '3.15.7' });
  const cli = pkg('GPL-3.0-only', { name: 'cli' });
  write('package-lock.json', { lockfileVersion: 3, packages: { 'node_modules/pake-cli': pake, 'node_modules/cli': cli } });
  write('node_modules/pake-cli/package.json', pake);
  write('node_modules/cli/package.json', cli);
  assert.deepEqual(checkPake(root), []);
});

test('Pake npm tools may state the license as an old { type } object', () => {
  const { root, write } = fixture();
  const pake = pkg('MIT', { name: 'pake-cli', version: '3.15.7' });
  const chain = pkg({ type: 'MIT', url: 'https://example.invalid/LICENCE' }, { name: 'config-chain' });
  write('package-lock.json', { lockfileVersion: 3, packages: { 'node_modules/pake-cli': pake, 'node_modules/config-chain': { ...chain, license: 'MIT' } } });
  write('node_modules/pake-cli/package.json', pake);
  write('node_modules/config-chain/package.json', chain);
  assert.deepEqual(checkPake(root), []);
  write('node_modules/config-chain/package.json', pkg({ url: 'https://example.invalid/LICENCE' }, { name: 'config-chain' }));
  assert.match(checkPake(root).join('\n'), /config-chain: missing license metadata for build tool/);
});
