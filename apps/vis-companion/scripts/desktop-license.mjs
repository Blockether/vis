import { spawnSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { existsSync, mkdtempSync, readFileSync, realpathSync, rmSync, writeFileSync } from 'node:fs';
import { homedir, tmpdir } from 'node:os';
import { basename, dirname, join, resolve } from 'node:path';
import { checkCargo, checkPake } from './license-check.mjs';

const CONFIG_WRITE = '    await fsExtra.outputJSON(configJsonPath, tauriConf2, { spaces: 4 });';
const TRIPLE = /^[a-z0-9_]+(?:-[a-z0-9_]+){2,3}$/;
const manifest = 'Cargo.toml';
const lock = 'Cargo.lock';
const digest = (path) => createHash('sha256').update(readFileSync(path)).digest('hex');

function replacePakeHook(source, hook, replacement) {
  if (source.split(hook).length !== 2) throw new Error(`Pake build hook changed: ${hook}`);
  return source.replace(hook, replacement);
}

export function patchPakeRunner(source) {
  source = replacePakeHook(source, CONFIG_WRITE, [
    '    tauriConf2.build.runner = JSON.parse(process.env.VIS_PAKE_LICENSE_RUNNER);',
    CONFIG_WRITE,
  ].join('\n'));
  // npm run finds the audited tools in the ancestor node_modules/.bin. Do not let
  // Pake install a second, untracked tool tree inside its package.
  source = replacePakeHook(source, 'let packageManagerCache = null;', "let packageManagerCache = 'npm';");
  return replacePakeHook(source, "await shellExec(getInstallCommand(packageManager, useCnMirror), timeout, {\n                ...buildEnv,\n                CI: 'true',\n            });", '/* Use the audited npm install. */');
}

// Flags that pick what Cargo builds without changing the dependency graph.
const BUILD_ONLY = new Set(['--release', '--bins']);

function cargoOptions(args) {
  const features = [];
  let target;
  for (let i = 0; i < args.length; i++) {
    const arg = args[i];
    if (arg === '--features' && /^[\w.,+ /?-]+$/.test(args[i + 1] ?? '')) {
      features.push(arg, args[++i]);
    } else if (arg === '--target' && !target && TRIPLE.test(args[i + 1] ?? '')) {
      target = args[++i];
    } else if (arg === '--no-default-features' || arg === '--all-features') {
      features.push(arg);
    } else if (!BUILD_ONLY.has(arg)) {
      throw new Error(`Unsupported desktop Cargo build argument: ${arg}`);
    }
  }
  return { target, features };
}

// True when a Cargo config file can set the build target: build.target or an include.
export function setsTarget(source) {
  let table = '';
  for (const raw of source.split('\n')) {
    const line = raw.replace(/#.*/, '').trim();
    const header = /^\[\s*([^\]]*?)\s*\]$/.exec(line);
    if (header) {
      table = header[1].replace(/["']/g, '');
      continue;
    }
    const key = /^([\w.\s"'-]+?)\s*=/.exec(line)?.[1].replace(/["'\s]/g, '');
    if (!key) continue;
    const path = table ? `${table}.${key}` : key;
    if (path === 'build.target' || path === 'build' || path === 'include') return true;
  }
  return false;
}

function implicitTarget(cwd, env, runCargo) {
  // Pake uses Cargo's host default on Linux x64 and looks in the unsuffixed target dir.
  // A Cargo config may silently change that target. Without an explicit target, refuse one that can.
  const configs = [resolve(cwd, env.CARGO_HOME || join(homedir(), '.cargo'))];
  for (let dir = cwd; ; dir = dirname(dir)) {
    configs.push(join(dir, '.cargo'));
    if (dir === dirname(dir)) break;
  }
  const files = configs.flatMap((dir) => ['config', 'config.toml'].map((file) => join(dir, file))).filter((file) => existsSync(file));
  if (env.CARGO_BUILD_TARGET || files.some((file) => setsTarget(readFileSync(file, 'utf8')))) {
    throw new Error('Cannot audit an implicit desktop Cargo target with Cargo configuration');
  }
  const host = /^host: (\S+)$/m.exec(runCargo(['-vV']))?.[1];
  if (!host || !TRIPLE.test(host)) throw new Error('Missing Cargo host target evidence');
  return host;
}

/** Audit the actual Tauri Cargo invocation before compiling with the same lock and options. */
export async function auditCargoBuild(args, { cwd, evidenceDir, env = process.env, run = spawnSync }) {
  cwd = realpathSync(cwd);
  const lockPath = join(cwd, lock);
  const manifestPath = join(cwd, manifest);
  if (!existsSync(lockPath)) throw new Error('Pake: missing Cargo.lock');
  const preparedManifest = digest(manifestPath);
  const options = cargoOptions(args);
  function cargo(cargoArgs, capture = true) {
    const result = run('cargo', cargoArgs, {
      cwd, env, encoding: 'utf8', maxBuffer: 64 * 1024 * 1024,
      stdio: capture ? ['ignore', 'pipe', 'inherit'] : 'inherit',
    });
    if (result.error) throw result.error;
    if (result.status !== 0) throw new Error(`Pake Cargo ${cargoArgs.join(' ')} failed`);
    return result.stdout;
  }
  const target = options.target ?? implicitTarget(cwd, env, cargo);
  const receipt = join(evidenceDir, target);
  // Pake can retry an AppImage build. Only count the latest attempt for this target.
  rmSync(receipt, { force: true });
  const metadataArgs = ['metadata', '--format-version', '1', '--filter-platform', target, ...options.features];
  // Vis adds rfd and Tauri can rewrite the prepared manifest. Resolve those changes once,
  // then audit and build with the resulting lock; Cargo cannot re-resolve during the build.
  cargo(metadataArgs);
  const preparedLock = digest(lockPath);
  const graph = JSON.parse(cargo([...metadataArgs, '--locked']));
  const root = graph.packages?.find(({ id }) => id === graph.resolve?.root);
  if (!root || realpathSync(root.manifest_path) !== manifestPath || realpathSync(graph.workspace_root) !== cwd) {
    throw new Error('Cargo graph did not resolve from the prepared Pake manifest and lock');
  }
  const issues = checkCargo(graph);
  if (issues.length) throw new Error(`Desktop Cargo license check failed for ${target}:\n${issues.join('\n')}`);
  function verifyInputs() {
    if (digest(lockPath) !== preparedLock || digest(manifestPath) !== preparedManifest) {
      throw new Error('Pake Cargo.lock or Cargo.toml changed during the audited build');
    }
  }
  verifyInputs();
  cargo(['build', ...args, '--locked'], false);
  verifyInputs();
  writeFileSync(receipt, preparedLock, { flag: 'wx' });
}

export function requireCargoEvidence(dir, targets) {
  const locks = new Set();
  for (const target of targets) {
    const receipt = join(dir, target);
    if (!existsSync(receipt)) throw new Error(`Pake did not complete an audited Cargo build for ${target}`);
    locks.add(readFileSync(receipt, 'utf8'));
  }
  if (locks.size !== 1 || !/^[a-f0-9]{64}$/.test([...locks][0])) {
    throw new Error('Pake Cargo builds did not share the same audited lock');
  }
}

export function checkDesktopPake(toolsDir) {
  const issues = checkPake(toolsDir);
  if (issues.length) throw new Error(`Desktop Pake license check failed:\n${issues.join('\n')}`);
  return digest(join(toolsDir, 'package-lock.json'));
}

export function checkDesktopDist(appDir) {
  const scan = spawnSync(process.execPath, ['scripts/license-check.mjs', 'dist'], { cwd: appDir, stdio: 'inherit' });
  if (scan.error) throw scan.error;
  if (scan.status !== 0) throw new Error('Desktop dist license check failed');
}

/** Run a private copy of pinned Pake with the audit as Tauri's build runner. */
export function runAuditedPake(pakeCli, args, { cwd, env }, targets) {
  const evidenceDir = realpathSync(mkdtempSync(join(tmpdir(), 'vis-desktop-license-')));
  const auditedCli = join(dirname(pakeCli), `.${basename(evidenceDir)}.mjs`);
  try {
    const source = patchPakeRunner(readFileSync(pakeCli, 'utf8'));
    const cargoDir = resolve(dirname(pakeCli), '..', 'src-tauri');
    // Tauri passes `build` as the first runner argument on all hosts. With Node as
    // the runner this names a script in its private cwd, avoiding a shell shim.
    const runner = [
      `import(${JSON.stringify(import.meta.url)})`,
      `  .then(({ auditCargoBuild }) => auditCargoBuild(process.argv.slice(2), ${JSON.stringify({ cwd: cargoDir, evidenceDir })}))`,
      '  .catch((error) => { console.error(error.message); process.exitCode = 1; });',
    ].join('\n');
    writeFileSync(join(evidenceDir, 'build'), runner, { flag: 'wx' });
    writeFileSync(auditedCli, source, { flag: 'wx' });
    const run = spawnSync(process.execPath, [auditedCli, ...args], {
      cwd,
      stdio: 'inherit',
      env: { ...env, VIS_PAKE_LICENSE_RUNNER: JSON.stringify({ cmd: process.execPath, cwd: evidenceDir }) },
    });
    if (run.error) throw run.error;
    requireCargoEvidence(evidenceDir, targets);
    return run;
  } finally {
    rmSync(auditedCli, { force: true });
    rmSync(evidenceDir, { recursive: true, force: true });
  }
}
