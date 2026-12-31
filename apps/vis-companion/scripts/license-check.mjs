import { approvedInput, approvedFont, checkFonts, fonts } from './license-font.mjs';
import { spawnSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { existsSync, lstatSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, realpathSync, rmSync } from 'node:fs';
import { basename, dirname, isAbsolute, join, relative, resolve, sep } from 'node:path';
import { tmpdir } from 'node:os';
import { fileURLToPath } from 'node:url';
import { PAKE_VERSION, RFD_DEPENDENCY } from './desktop-package.mjs';

// CI (from apps/vis-companion with npm ci complete and the version synced):
//   node scripts/license-check.mjs web-builds "$RUNNER_TEMP/companion-license"
// Android: after Capacitor sync/prepare, run from android/:
//   ./gradlew -I ../scripts/license-android.init.gradle -PvisLicenseOutput="$RUNNER_TEMP/android.json" :app:visLicenseGraph
//   node ../scripts/license-check.mjs android "$RUNNER_TEMP/android.json" ANDROID_EVIDENCE_JSON
// Android evidence is keyed by component ID and artifact name, with {sha256,
// license, embedded: { [memberPath]: {sha256, license} }} from archive review.
// Capacitor projects are built from npm packages. Their evidence is keyed by
// project path, with {package, integrity, license} from the npm lock.
// native/android/accepted-terms.json lists proprietary files whose terms the user
// accepted: {[componentID]: {file, sha256, terms, acceptedAt}}. Only the user adds
// an entry. A new version has a new ID and digest, so the check asks again.
// iOS: use the App workspace's Package.resolved and the checkouts from its locked
// package resolution. Evidence is keyed by pin identity: {location, revision,
// file, sha256, license, binaries?}. Binary evidence is keyed by target name
// with {url, sha256, license}, from review of that exact archive.
// Desktop: pass the actual prepared Pake tools directory and run for each Rust
// target, passing the same default-feature mode and named features as the build.
// Use the same lockfiles and resolved inputs for build and scan.
// This screens metadata, not license texts in final installers, use of
// trademarks, bundled system libraries, source offers or tool execution safety.
const app = resolve(import.meta.dirname, '..');
const readJson = (file) => JSON.parse(readFileSync(file, 'utf8'));
export const digest = (file) => createHash('sha256').update(readFileSync(file)).digest('hex');
const own = (value, key) => Object.hasOwn(value, key);
const text = (value) => typeof value === 'string' && value.trim().length > 0;
const posix = (path) => path.split(sep).join('/');
const inside = (root, path) => {
  const rel = relative(root, path);
  return rel && !isAbsolute(rel) && rel !== '..' && !rel.startsWith(`..${sep}`);
};

function files(root, dir = root) {
  return readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
    const path = join(dir, entry.name);
    if (entry.isDirectory()) return files(root, path);
    if (entry.isFile()) return [posix(relative(root, path))];
    throw new Error(`${path}: expected a regular file or directory`);
  });
}

// Use only the global project allowlist, not Cargo's crate-specific exceptions.
const policy = readFileSync(join(app, '../../deny.toml'), 'utf8');
const section = policy.match(/\[licenses\][\s\S]*?^allow = \[([^\]]+)\]/m);
if (!section) throw new Error('Missing license allow list');
const allowed = new Set([...section[1].matchAll(/"([^"]+)"/g)].map((match) => match[1]));

export function permitted(expression) {
  if (!text(expression)) return false;
  const tokens = expression.match(/[^\s()]+|[()]/g);
  let i = 0;
  const atom = () => {
    if (tokens[i] === '(') {
      i++;
      const value = or();
      if (tokens[i++] !== ')') throw new Error('expected )');
      return value;
    }
    let id = tokens[i++];
    if (!/^[\w][\w.-]*\+?$/.test(id ?? '') || ['AND', 'OR', 'WITH', 'NONE', 'NOASSERTION', 'UNLICENSED'].includes(id)) throw new Error('expected license identifier');
    if (tokens[i] === 'WITH') {
      i++;
      const exception = tokens[i++];
      if (!/^[\w][\w.-]*$/.test(exception ?? '') || ['AND', 'OR', 'WITH'].includes(exception)) throw new Error('expected exception identifier');
      id += ` WITH ${exception}`;
    }
    return allowed.has(id);
  };
  const and = () => {
    let value = atom();
    while (tokens[i] === 'AND') {
      i++;
      const next = atom();
      value = value && next;
    }
    return value;
  };
  const or = () => {
    let value = and();
    while (tokens[i] === 'OR') {
      i++;
      const next = and();
      value = value || next;
    }
    return value;
  };
  try {
    const value = or();
    return i === tokens.length && value;
  } catch {
    return false;
  }
}

function product(issues, label, license) {
  if (!text(license)) issues.push(`${label}: missing license metadata`);
  else if (!permitted(license)) issues.push(`${label}: license not permitted by the distribution allowlist: ${license}`);
}

const packagePath = /^(?:node_modules\/(?:@[\w.-]+\/)?[\w][\w.-]*(?:\/|$))+$/;
const nativeNpm = /(?:^|\/)node_modules\/@capacitor\/(android|ios)$/;
const source = (entry) => /^https:\/\/registry\.npmjs\.org\/[^\s]+$/.test(entry.resolved ?? '') && /^sha(?:256|384|512)-[A-Za-z0-9+/]+=*$/.test(entry.integrity ?? '');

export function checkNpm(root) {
  const manifest = readJson(join(root, 'package.json'));
  const { lockfileVersion, packages } = readJson(join(root, 'package-lock.json'));
  if (lockfileVersion !== 3 || !packages?.[''] || Object.keys(packages).length < 2) throw new Error('Expected a nonempty npm v3 packages graph');
  const issues = [];
  for (const field of ['dependencies', 'devDependencies', 'optionalDependencies', 'peerDependencies']) {
    const declared = Object.entries(manifest[field] ?? {});
    const locked = packages[''][field] ?? {};
    if (declared.length !== Object.keys(locked).length || declared.some(([name, version]) => locked[name] !== version)) {
      issues.push(`package-lock.json: stale or incomplete root ${field}`);
    }
  }
  for (const [path, entry] of Object.entries(packages)) {
    checkNpmEdges(issues, packages, path, entry);
    if (!path) continue;
    if (!packagePath.test(path) || path.split('/').includes('..') || !text(entry.version) || entry.link) {
      issues.push(`${path}: unsupported npm lock entry`);
      continue;
    }
    const parent = path.slice(0, path.lastIndexOf('/node_modules/'));
    if (!source(entry) && !(entry.inBundle === true && parent && own(packages, parent) && source(packages[parent]))) {
      issues.push(`${path}: missing registry URL or integrity`);
    }

    if (own(fonts, path)) {
      if (!approvedFont(root, path, entry)) issues.push(`${path}: unapproved font package or files`);
      continue;
    }
    if (entry.dev !== true || entry.devOptional || nativeNpm.test(path)) product(issues, path, entry.license);
    else tool(issues, path, entry.license, join(root, path));
  }
  return { issues, packages };
}

// Old npm packages, such as config-chain, state the license as { type, url }.
function licenseName(license) {
  return typeof license?.type === 'string' ? license.type : license;
}

function tool(issues, label, license, dir) {
  if (!text(license) || /^(UNLICENSED|NONE|NOASSERTION)$/i.test(license.trim())) {
    issues.push(`${label}: missing license metadata for build tool`);
  } else if (license.startsWith('SEE LICENSE IN ')) {
    const name = license.slice('SEE LICENSE IN '.length);
    const file = dir && join(dir, name);
    if (!/^[\w.-]+$/.test(name) || !file || !existsSync(file) || !lstatSync(file).isFile() || !text(readFileSync(file, 'utf8'))) issues.push(`${label}: missing referenced tool license text`);
  }
}

const npmParent = (path) => path.includes('/node_modules/') ? path.slice(0, path.lastIndexOf('/node_modules/')) : '';

function checkNpmEdges(issues, packages, path, entry) {
  // Require all optional entries in the portable lock. A missing entry has no
  // os/cpu/libc metadata to prove it cannot be selected on a release runner.
  for (const field of ['dependencies', 'devDependencies', 'optionalDependencies', 'peerDependencies']) {
    for (const name of Object.keys(entry[field] ?? {})) {
      if (field === 'peerDependencies' && entry.peerDependenciesMeta?.[name]?.optional === true) continue;
      const start = field === 'peerDependencies' ? npmParent(path) : path;
      if (!lockedDependency(packages, start, name)) issues.push(`${path || 'package-lock.json'}: ${field === 'dependencies' ? 'dependency' : field} ${name} is absent from the npm lock`);
    }
  }
}

function lockedDependency(packages, path, name) {
  while (path) {
    if (own(packages, `${path}/node_modules/${name}`)) return true;
    path = npmParent(path);
  }
  return own(packages, `node_modules/${name}`);
}

function installed(issues, root, packages, path) {
  const lock = own(packages, path) ? packages[path] : undefined;
  const actual = readJson(join(root, path, 'package.json'));
  if (!lock || actual.version !== lock.version || actual.license !== lock.license || actual.name !== (lock.name ?? path.split('node_modules/').at(-1))) {
    issues.push(`${path}: installed package does not match the license metadata in the lock`);
  }
  if (!own(fonts, path) || !approvedFont(root, path, lock)) product(issues, path, actual.license);
}

// Vis assets are covered by the repository LICENSE. Justice's MIT notice is vendored.
const publicFiles = {
  'THIRD_PARTY_NOTICES.txt': ['ISC AND MIT', '2ba3b7b5d73092f422786e5b56650abbd03129513314747dbe885e0fd7213849'],
  'assets/apple-touch-icon.png': ['Apache-2.0', '6c43051fe301d1fbed0d9afe15968d46bd564a17711b17d220fa8f5f2f9258cf'],
  'assets/vis-icon.svg': ['Apache-2.0', 'd5c2831368b7c3a76c84fb65b45210fdc98c3f190bf4b616a5a8b77ed7cd901e'],
  'assets/vis.svg': ['Apache-2.0', 'bdf063fe558e22c0800c3e8091fc262482b5e7b031c6f8eddf1f646bf4913c06'],
  'sw.js': ['Apache-2.0', '0684d8d11f908e0699ce35168f96dda46e30d060b8c8f8e04940cd1fa9e55855'],
  'vis-logo.png': ['Apache-2.0', 'ea7e0d8689f6a43625d1dd7c5e696c064987c394056d5c93565d4eebf6108c3b'],
  'justice-LICENSE.txt': ['MIT', '6a474c551283af7cda609b9dae1648b1c890f2ade62581f670c558a7a827bae6'],
};
const generated = /^(?:\0(?:vite\/modulepreload-polyfill\.js|vite\/preload-helper\.js|commonjsHelpers\.js|rolldown:runtime(?:[\w:./-]*)?)|vite\/modulepreload-polyfill)$/;

export function checkWeb(root, out, packages, records) {
  const issues = [];
  const expected = new Map();
  const owners = new Set();
  const contract = resolve(root, '../../contract');
  const sdkInputs = new Set(['theme.ts', 'theme.generated.ts', 'network.ts'].map(name => resolve(root, '../../plugins/sdk', name)));
  for (const record of records) {
    const lock = join(root, 'package-lock.json');
    if (!existsSync(lock) || record.npmLockSha256 !== digest(lock)) issues.push('Web evidence does not match the npm lock digest');
    if (!Array.isArray(record.modules) || !record.modules.length) issues.push('Missing web input module evidence');
    for (const [name, hash] of Object.entries(record.files)) {
      if (expected.has(name)) issues.push(`${name}: output is claimed by more than one web build`);
      expected.set(name, hash);
    }
    for (const id of record.modules ?? []) {
      if (id === '\0rolldown/runtime.js' || id === 'rolldown/runtime.js') {
        owners.add('node_modules/rolldown');
        continue;
      }
      if (generated.test(id)) {
        owners.add('node_modules/vite');
        continue;
      }
      // CommonJS proxies and Vite queries refer back to the same module.
      const path = id.startsWith('app:') ? resolve(root, id.slice(4)) : id;
      if (sdkInputs.has(path)) continue;
      if (isAbsolute(path) && inside(contract, path) && /^(engine|schema)\/[^/]+\.json$/.test(posix(relative(contract, path)))) continue;
      const rel = isAbsolute(path) && inside(root, path) ? posix(relative(root, path)) : id;
      const owner = rel.match(/^((?:node_modules\/(?:@[\w.-]+\/)?[\w.-]+\/)*node_modules\/(?:@[\w.-]+\/)?[\w.-]+)\//)?.[1];
      if (own(fonts, owner) && !approvedInput(owner, rel)) issues.push(`${rel}: unapproved font input`);
      if (owner && isAbsolute(path) && inside(root, path) && packagePath.test(owner)) owners.add(owner);
      else if (!isAbsolute(path) || !inside(root, path) || !(/^(src\/|index\.html$|transcript-export\.html$)/.test(rel))) issues.push(`${id}: unknown web input provenance`);
    }
  }
  for (const owner of [...owners].sort()) installed(issues, root, packages, owner);
  const exportOnly = records.length === 1 && records[0].mode === 'export';
  for (const name of exportOnly ? [] : files(join(root, 'public'))) {
    const [license, sha256] = own(publicFiles, name) ? publicFiles[name] : [];
    product(issues, `public/${name}`, license);
    const actual = digest(join(root, 'public', name));
    if (sha256 && actual !== sha256) issues.push(`public/${name}: digest does not match license evidence`);
    if (!expected.has(name)) expected.set(name, sha256 ?? actual);
    else issues.push(`${name}: build output overlaps a public asset`);
  }
  const outputs = exportOnly ? ['transcript-export.html'] : [...files(out)];
  if (Object.keys(fonts).some((font) => own(packages, font))) issues.push(...checkFonts(out, outputs));
  for (const name of outputs) {
    if (!expected.has(name)) issues.push(`${name}: unaccounted web output`);
    else if (expected.get(name) !== digest(join(out, name))) issues.push(`${name}: web output digest mismatch`);
    expected.delete(name);
  }
  for (const name of expected.keys()) issues.push(`${name}: missing web output`);
  return issues;
}

// Maven calls the same license by several names. Do not infer terms from free text.
const mavenNames = {
  'Apache 2.0': 'Apache-2.0',
  'Apache License, Version 2.0': 'Apache-2.0',
  'Apache License 2.0': 'Apache-2.0',
  'The Apache License, Version 2.0': 'Apache-2.0',
  'The Apache Software License, Version 2.0': 'Apache-2.0',
  'MIT License': 'MIT',
  'The MIT License': 'MIT',
};

// Some POMs name their terms vaguely. Read these only for the exact group, name and URL.
const pomTerms = new Map([
  ['io.ionic.libs', 'License', 'https://github.com/OutSystems/OSBarcodeLib-Android/blob/main/LICENSE', 'MIT'],
  ['io.ionic.libs', 'License', 'https://github.com/ionic-team/ion-android-camera/blob/main/docs/LICENSE', 'MIT'],
  ['io.ionic.libs', 'License', 'https://github.com/ionic-team/ion-android-filesystem/blob/main/LICENSE', 'MIT'],
  ['androidx.camera', 'BSD License', 'https://chromium.googlesource.com/libyuv/libyuv/+/refs/heads/main/README.chromium', 'BSD-3-Clause'],
].map(([group, name, url, license]) => [JSON.stringify([group, name, url]), license]));

/** The SPDX expression of a module's POM licenses, or their raw names when unknown. */
export function pomLicense(id, licenses) {
  // POMs do not state whether multiple licenses are alternatives.
  return licenses?.map(({ name, url }) => pomTerms.get(JSON.stringify([id.split(':')[0], name, url]))
    ?? (own(mavenNames, name) ? mavenNames[name] : name)).join(' AND ');
}

/** The npm package that supplies the sources of a Capacitor Android project. */
export function projectPackage(root, { id, dir }) {
  const path = posix(relative(root, dir));
  // The Capacitor CLI writes this project from its template.
  if (id === ':capacitor-cordova-android-plugins' && path === 'android/capacitor-cordova-android-plugins') return 'node_modules/@capacitor/cli';
  const name = path.replace(/\/(android|capacitor)$/, '').replace(/^(node_modules\/@capacitor\/android)\/capacitor$/, '$1');
  return packagePath.test(name) ? name : undefined;
}

const nativeLibrary = /\.(aar|jar|zip|apk|so(\.[\w.-]+)?|dex|a|o|dll|dylib|wasm)$/i;

function termsAccepted(entry, { id, licenses }, artifacts) {
  const mine = artifacts.filter((artifact) => artifact.id === id);
  return mine.length === 1 && licenses?.length === 1
    && entry.file === mine[0].name
    && /^[a-f0-9]{64}$/.test(entry.sha256 ?? '') && entry.sha256 === mine[0].sha256
    && text(entry.terms) && entry.terms === licenses[0].url
    && /^\d{4}-\d{2}-\d{2}$/.test(entry.acceptedAt ?? '');
}

export function checkAndroid(graph, root, packages, evidence = {}, accepted = {}) {
  const issues = [];
  if (!Array.isArray(graph.modules) || !graph.modules.length || !Array.isArray(graph.projects) || !Array.isArray(graph.artifacts)) throw new Error('Expected a nonempty Android release runtime graph');
  const terms = new Set();
  const modules = new Map(graph.modules.map((module) => [module.id, module]));
  for (const [id, entry] of Object.entries(accepted)) {
    const module = modules.get(id);
    if (module && termsAccepted(entry, module, graph.artifacts)) terms.add(id);
    else issues.push(`${id}: accepted terms do not match a resolved Android artifact`);
  }
  for (const { id, licenses } of graph.modules) {
    if (!terms.has(id)) product(issues, id, pomLicense(id, licenses));
  }
  const components = new Set([...graph.modules, ...graph.projects].map(({ id }) => id));
  const artifacts = new Map();
  function binary(label, actual, item) {
    if (!/^[a-f0-9]{64}$/.test(actual ?? '') || !item || item.sha256 !== actual) issues.push(`${label}: missing digest-bound Android license evidence`);
    else product(issues, label, item.license);
  }
  for (const { id, name, path, sha256, embedded } of graph.artifacts) {
    if (!components.has(id) || !text(name) || !embedded || Array.isArray(embedded) || typeof embedded !== 'object') throw new Error('Invalid Android artifact inventory');
    if (!text(path) || !isAbsolute(path) || basename(path) !== name || !existsSync(path) || !lstatSync(path).isFile() || digest(path) !== sha256) issues.push(`${id}/${name}: Android artifact changed or missing since graph collection`);
    const names = artifacts.get(id) ?? new Set();
    if (names.has(name)) throw new Error(`Duplicate Android artifact: ${id}/${name}`);
    names.add(name);
    artifacts.set(id, names);
    const component = own(evidence, id) ? evidence[id] : {};
    const item = own(component, name) ? component[name] : undefined;
    if (!terms.has(id)) binary(`${id}/${name}`, sha256, item);
    for (const [member, hash] of Object.entries(embedded)) {
      binary(`${id}/${name}!/${member}`, hash, own(item?.embedded ?? {}, member) ? item.embedded[member] : undefined);
    }
  }
  // Only metadata can show that a module has no file of its own: it is a BOM, its
  // POM says so, or each selected variant points at another module that has the file.
  for (const { id, platform, pomOnly, redirects } of graph.modules) {
    const redirected = redirects?.length > 0 && redirects.every((target) => target !== id && artifacts.has(target));
    if (!artifacts.has(id) && platform !== true && pomOnly !== true && !redirected) issues.push(`${id}: missing resolved Android artifact`);
  }
  // Gradle builds these projects from npm sources, so there is no published file to
  // compare. npm ci verifies the integrity; this binds the reviewed license to it.
  for (const project of graph.projects) {
    const { id, dir } = project;
    const path = projectPackage(root, project);
    if (!path) {
      issues.push(`${id}: unknown Android project ${dir}`);
      continue;
    }
    const lock = own(packages, path) ? packages[path] : undefined;
    const item = own(evidence, id) ? evidence[id] : undefined;
    if (!lock || !source(lock) || !item || item.package !== path || item.integrity !== lock.integrity || item.license !== lock.license) {
      issues.push(`${id}: missing npm-integrity-bound Android license evidence`);
    }
    installed(issues, root, packages, path);
    // Gradle writes its own output to build/.
    const libraries = files(dir).filter((name) => !name.startsWith('build/') && nativeLibrary.test(name));
    for (const name of libraries) issues.push(`${id}/${name}: prebuilt library needs separate license evidence`);
    if (path === 'node_modules/@capacitor/cli' && existsSync(join(dir, 'src/main')) && files(join(dir, 'src/main')).some((name) => name !== 'AndroidManifest.xml' && !name.endsWith('/.gitkeep'))) issues.push(`${id}: generated Cordova payload needs separate license evidence`);
  }
  return issues;
}

function run(command, args, cwd, env = process.env) {
  const result = spawnSync(command, args, { cwd, env, encoding: 'utf8', maxBuffer: 64 * 1024 * 1024 });
  if (result.error) throw result.error;
  if (result.status !== 0) throw new Error(`${command} failed (${result.status}): ${result.stderr || result.stdout}`);
  return result.stdout.trim();
}

export function checkSwift(lock, evidence, checkouts, local) {
  if (![2, 3].includes(lock.version) || !Array.isArray(lock.pins) || !lock.pins.length) throw new Error('Expected resolved Swift pins');
  const issues = [];
  const pins = new Map(lock.pins.map((pin) => [pin.identity, pin]));
  if (pins.size !== lock.pins.length) throw new Error('Duplicate Swift pins');
  const seen = new Set();
  function scanManifest(dir, label, binaries = {}) {
    if (seen.has(dir)) return;
    seen.add(dir);
    const scratch = mkdtempSync(join(tmpdir(), 'vis-license-swift-'));
    let manifest;
    try {
      manifest = JSON.parse(run('swift', ['package', '--package-path', dir, '--scratch-path', scratch, 'dump-package'], dir));
    } finally {
      rmSync(scratch, { recursive: true, force: true });
    }
    for (const target of manifest.targets) {
      if (target.type !== 'binary') continue;
      const details = own(binaries, target.name) ? binaries[target.name] : undefined;
      const binary = `${label}:${target.name}`;
      if (!details || !text(target.url) || !/^[a-f0-9]{64}$/.test(target.checksum ?? '') || details.url !== target.url || details.sha256 !== target.checksum) {
        issues.push(`${binary}: missing checksum-bound Swift binary license evidence`);
      } else product(issues, binary, details.license);
    }
    for (const dependency of manifest.dependencies) {
      if (dependency.sourceControl?.length === 1) {
        const source = dependency.sourceControl[0];
        const pin = pins.get(source.identity);
        if (!pin || source.location.remote?.[0]?.urlString !== pin.location) issues.push(`${label}: missing resolved Swift pin for ${source.identity}`);
      } else if (local && dependency.fileSystem?.length === 1) {
        const path = resolve(dependency.fileSystem[0].path);
        const rel = posix(relative(local.root, path));
        if (inside(local.root, path) && packagePath.test(rel)) {
          installed(issues, local.root, local.packages, rel);
          scanManifest(path, rel);
        } else issues.push(`${label}: unknown local Swift package ${path}`);
      } else issues.push(`${label}: unsupported Swift dependency`);
    }
  }
  if (local) scanManifest(join(local.root, 'ios/App/CapApp-SPM'), 'CapApp-SPM');
  for (const pin of lock.pins) {
    const { identity, location, state, kind } = pin;
    const item = own(evidence, identity) ? evidence[identity] : undefined;
    if (kind !== 'remoteSourceControl' || !/^[\w.-]+$/.test(identity) || !/^[a-f0-9]{40}$/.test(state?.revision ?? '') || !item || item.location !== location || item.revision !== state.revision || !/^[a-f0-9]{64}$/.test(item.sha256 ?? '')) {
      issues.push(`${identity}: missing revision-bound Swift license evidence`);
      continue;
    }
    // Package identity is case-insensitive; checkout directory names need not be.
    const checkout = readdirSync(checkouts).find((dir) => dir.toLowerCase() === identity.toLowerCase());
    const dir = checkout && join(checkouts, checkout);
    if (!dir || run('git', ['rev-parse', 'HEAD'], dir) !== state.revision || !/^LICEN[CS]E[\w.-]*$/i.test(item.file ?? '') || !existsSync(join(dir, item.file)) || !lstatSync(join(dir, item.file)).isFile() || digest(join(dir, item.file)) !== item.sha256) {
      issues.push(`${identity}: Swift checkout or license text does not match the evidence`);
      continue;
    }
    const hidden = run('git', ['ls-files', '-v'], dir).split('\n').some((entry) => /^[a-zS] /.test(entry));
    if (hidden || run('git', ['rev-parse', '--show-toplevel'], dir) !== realpathSync(dir) || run('git', ['status', '--porcelain', '--untracked-files=all', '--ignored=matching', '--ignore-submodules=none'], dir)) {
      issues.push(`${identity}: Swift checkout contains modified or extra inputs`);
      continue;
    }
    product(issues, identity, item.license);
    scanManifest(dir, identity, item.binaries);
  }
  return issues;
}

// Cargo's old `/` separator means OR. Read it only in Cargo metadata.
const cargoLicense = (license) => (text(license) ? license.replace(/\s*\/\s*/g, ' OR ') : license);

// Reviewed exceptions in the Pake desktop graph, bound to exact crates.io versions.
// MPL-2.0 covers only the files of these unmodified crates (MPL sections 3.2–3.3).
const CRATES_IO = 'registry+https://github.com/rust-lang/crates.io-index';
const desktopExceptions = {
  'cssparser@0.29.6': 'MPL-2.0',
  'dtoa-short@0.3.5': 'MPL-2.0',
  'option-ext@0.2.0': 'MPL-2.0',
  'selectors@0.24.0': 'MPL-2.0',
};

// The Pake app crate is GPL-3.0-or-later. Accept it only as the pinned local root.
function reviewed(pkg, root) {
  if (pkg?.id === root) return pkg.source == null && pkg.name === 'pake' && pkg.version === PAKE_VERSION && pkg.license === 'GPL-3.0-or-later';
  const key = `${pkg?.name}@${pkg?.version}`;
  return pkg?.source === CRATES_IO && own(desktopExceptions, key) && desktopExceptions[key] === pkg.license;
}

export function checkCargo(metadata) {
  const { resolve: graph, packages } = metadata;
  if (!graph?.root || !Array.isArray(graph.nodes) || !graph.nodes.some(({ id }) => id === graph.root) || !Array.isArray(packages)) throw new Error('Expected a resolved desktop Cargo graph');
  const byId = new Map(packages.map((pkg) => [pkg.id, pkg]));
  const issues = [];
  const nodes = new Map(graph.nodes.map((node) => [node.id, node]));
  const uses = new Map();
  function visit(id, shipped) {
    if (uses.get(id) === true || uses.get(id) === shipped) return;
    const node = nodes.get(id);
    if (!node || !Array.isArray(node.deps)) throw new Error(`${id}: missing Cargo dependency edges`);
    uses.set(id, shipped);
    for (const dep of node.deps) {
      if (!Array.isArray(dep.dep_kinds) || !dep.dep_kinds.length || dep.dep_kinds.some(({ kind }) => ![null, 'build', 'dev'].includes(kind))) throw new Error(`${id}: missing or unknown Cargo edge kind`);
      if (dep.dep_kinds.every(({ kind }) => kind === 'dev')) continue;
      const target = byId.get(dep.pkg)?.targets;
      if (!Array.isArray(target) || !target.length) throw new Error(`${dep.pkg}: missing Cargo target metadata`);
      const procMacro = target.some(({ kind }) => kind.includes('proc-macro'));
      visit(dep.pkg, shipped && !procMacro && dep.dep_kinds.some(({ kind }) => kind === null));
    }
  }
  visit(graph.root, true);
  for (const [id, shipped] of uses) {
    const pkg = byId.get(id);
    if (shipped) {
      if (!reviewed(pkg, graph.root)) product(issues, id, cargoLicense(pkg?.license));
    }
    else if (!text(pkg?.license) && text(pkg?.license_file) && text(pkg.manifest_path)) {
      tool(issues, id, `SEE LICENSE IN ${basename(pkg.license_file)}`, dirname(resolve(dirname(pkg.manifest_path), pkg.license_file)));
    }
    else tool(issues, id, pkg?.license);
  }
  return issues;
}

export function checkPake(tools) {
  const issues = [];
  const lockFile = join(tools, 'package-lock.json');
  const lock = existsSync(lockFile) && readJson(lockFile);
  if (lock?.lockfileVersion !== 3 || !lock.packages?.['node_modules/pake-cli']) issues.push('Pake: missing npm v3 lock for the desktop tool tree installed outside the Companion lock');
  const paths = new Set();
  function scan(dir) {
    if (!existsSync(dir)) return;
    for (const entry of readdirSync(dir, { withFileTypes: true })) {
      if (entry.name === '.bin' || entry.name === '.package-lock.json') continue;
      const path = join(dir, entry.name);
      if (!entry.isDirectory()) throw new Error(`${path}: unexpected Pake npm tree entry`);
      if (entry.name.startsWith('@')) {
        scan(path);
        continue;
      }
      const rel = posix(relative(tools, path));
      paths.add(rel);
      const pkg = readJson(join(path, 'package.json'));
      if (rel === 'node_modules/pake-cli' && (pkg.name !== 'pake-cli' || pkg.version !== PAKE_VERSION)) issues.push(`${rel}: expected pinned Pake version ${PAKE_VERSION}`);
      const license = licenseName(pkg.license);
      tool(issues, rel, license, path);
      if (!lock || !own(lock.packages ?? {}, rel) || !source(lock.packages[rel]) || lock.packages[rel].version !== pkg.version || licenseName(lock.packages[rel].license) !== license) issues.push(`${rel}: missing matching Pake lock metadata`);
      scan(join(path, 'node_modules'));
      if (rel === 'node_modules/pake-cli') scan(join(path, 'src-tauri/node_modules'));
    }
  }
  scan(join(tools, 'node_modules'));
  if (!paths.has('node_modules/pake-cli')) issues.push('Pake: missing installed pake-cli');
  for (const [path, entry] of Object.entries(lock?.packages ?? {})) {
    if (!path) continue;
    checkNpmEdges(issues, lock.packages, path, entry);
    if (!source(entry)) issues.push(`${path}: missing Pake registry URL or integrity`);
    if (!paths.has(path)) {
      if (!entry.optional) issues.push(`${path}: missing installed Pake dependency`);
      tool(issues, path, entry.license);
    }
  }
  return issues;
}

function buildWeb(out, packages, profile) {
  const evidence = join(out, 'node_modules/.vis-licenses');
  mkdirSync(evidence, { recursive: true });
  const modes = profile === 'build-dist' ? ['production'] : profile === 'build-web' ? ['web', 'export'] : profile === 'build-export' ? ['export'] : ['production', 'web', 'export'];
  const records = new Map();
  for (const mode of modes) {
    const sidecar = join(evidence, `${mode}.json`);
    const dir = join(out, mode === 'production' ? 'dist' : 'dist-web');
    run(process.execPath, ['node_modules/vite/bin/vite.js', 'build', '--config', 'scripts/license-vite.config.ts', '--mode', mode, '--outDir', dir], app, { ...process.env, VIS_LICENSE_OUTPUT: sidecar });
    const record = readJson(sidecar);
    const page = mode === 'export' ? 'transcript-export.html' : 'index.html';
    if (record.mode !== mode || !own(record.files, page)) throw new Error(`Missing ${mode} output`);
    records.set(mode, record);
  }
  const issues = [];
  if (records.has('production')) issues.push(...checkWeb(app, join(out, 'dist'), packages, [records.get('production')]));
  if (records.has('export')) {
    const pages = [records.get('export')];
    if (records.has('web')) pages.unshift(records.get('web'));
    issues.push(...checkWeb(app, join(out, 'dist-web'), packages, pages));
  }
  return issues;
}

function main([profile, ...args]) {
  const counts = { dist: 0, 'build-dist': 0, 'build-web': 0, 'build-export': 0, npm: 0, 'web-builds': 1, web: 3, android: 2, ios: 3 };
  const desktop = profile === 'desktop' && args.length >= 3 && ['--default-features', '--no-default-features'].includes(args[2]) && args.slice(3).every((feature) => /^[\w][\w./+-]*$/.test(feature));
  if (!desktop && (!profile || !own(counts, profile) || (args.length !== counts[profile] && !(profile === 'web' && args.length === 2)))) {
    throw new Error('Usage: license-check.mjs npm | dist | build-dist | build-web | build-export | web-builds NEW_DIR | web OUT BASE_JSON [EXPORT_JSON] | android GRADLE_JSON EVIDENCE_JSON | ios PACKAGE_RESOLVED EVIDENCE_JSON CHECKOUTS | desktop PAKE_TOOLS CARGO_TARGET (--default-features | --no-default-features) [FEATURE ...]');
  }
  const { issues, packages } = checkNpm(app);
  if (profile === 'dist') {
    const record = readJson(join(app, 'node_modules/.vis-licenses/production.json'));
    if (record.mode !== 'production' || !own(record.files, 'index.html')) throw new Error('Missing production build evidence');
    issues.push(...checkWeb(app, join(app, 'dist'), packages, [record]));
  } else if (profile === 'web-builds' || profile.startsWith('build-')) {
    if (issues.length) throw new Error(issues.join('\n'));
    const out = profile === 'web-builds' ? resolve(args[0]) : app;
    if (profile === 'web-builds') mkdirSync(out);
    issues.push(...buildWeb(out, packages, profile));
  } else if (profile === 'web') {
    const records = args.slice(1).map(readJson);
    const mode = records[0]?.mode;
    if (!own(records[0]?.files ?? {}, 'index.html') || !(
      (mode === 'production' && records.length === 1) ||
      (mode === 'web' && records[1]?.mode === 'export' && own(records[1].files ?? {}, 'transcript-export.html'))
    )) throw new Error('Missing base or export web build evidence');
    issues.push(...checkWeb(app, resolve(args[0]), packages, records));
  } else if (profile === 'android') {
    issues.push(...checkAndroid(readJson(args[0]), app, packages, readJson(args[1]), readJson(join(app, 'native/android/accepted-terms.json'))));
  } else if (profile === 'ios') {
    issues.push(...checkSwift(readJson(args[0]), readJson(args[1]), resolve(args[2]), { root: app, packages }));
  } else if (profile === 'desktop') {
    const tools = resolve(args[0]);
    issues.push(...checkPake(tools));
    const cwd = join(tools, 'node_modules/pake-cli/src-tauri');
    if (!existsSync(join(cwd, 'Cargo.lock'))) issues.push('Pake: missing desktop Cargo.lock');
    else if (!readFileSync(join(cwd, 'Cargo.toml'), 'utf8').includes(RFD_DEPENDENCY)) issues.push('Pake: Cargo graph must come from the prepared Vis desktop host');
    else {
      const flags = args[2] === '--no-default-features' ? [args[2]] : [];
      if (args.length > 3) flags.push('--features', args.slice(3).join(','));
      issues.push(...checkCargo(JSON.parse(run('cargo', ['metadata', '--locked', '--offline', '--format-version', '1', '--filter-platform', args[1], ...flags], cwd))));
    }
  }
  if (issues.length) throw new Error([...new Set(issues)].join('\n'));
  console.log(`Companion ${profile}: metadata screen passed; not release approval.`);
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  try {
    main(process.argv.slice(2));
  } catch (error) {
    console.error(error.message);
    process.exitCode = 1;
  }
}
