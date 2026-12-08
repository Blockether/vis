#!/usr/bin/env node
/**
 * ONE version for the whole product.
 *
 * The workspace version in the repo-root `Cargo.toml` is the single source of
 * truth. A regular Vis release tag must match it exactly, and the gateway, the
 * terminal client and the companion app all read that same value. App-only store rebuilds keep the marketing version
 * and get a new git-derived build number instead of inventing an app version.
 *
 * `package.json` and the root package in `package-lock.json` still need valid
 * npm versions because Vite injects the package value as `__VIS_APP_VERSION__`.
 * They are MIRRORS that `syncPackageVersion()` stamps from that version; every
 * prepare/release/build entry point calls it first.
 *
 * Run directly to sync + print:  node scripts/version.mjs
 */
import { readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const scriptsDir = dirname(fileURLToPath(import.meta.url));
export const appDir = join(scriptsDir, '..');
export const repoRoot = join(appDir, '..', '..');
export const visVersionFile = join(repoRoot, 'Cargo.toml');
const packageFile = join(appDir, 'package.json');
const packageLockFile = join(appDir, 'package-lock.json');
const changelogFile = join(repoRoot, 'CHANGELOG.md');
/**
 * The product version: `[workspace.package] version` in the repo-root Cargo.toml.
 * A release build sets `VIS_RELEASE_VERSION` from its tag, so the app and its
 * installers carry the version of the tag.
 */
export function visVersion() {
  const release = process.env.VIS_RELEASE_VERSION?.trim();
  if (release) {
    if (!/^\d+\.\d+\.\d+$/.test(release)) {
      throw new Error(`VIS_RELEASE_VERSION "${release}" is not a release version X.Y.Z`);
    }
    return release;
  }
  const manifest = readFileSync(visVersionFile, 'utf8');
  const section = /^\[workspace\.package\]\s*$([\s\S]*?)(?=^\[|(?![\s\S]))/m.exec(manifest)?.[1] ?? '';
  const raw = /^version\s*=\s*"([^"]*)"/m.exec(section)?.[1] ?? '';
  if (!/^\d+\.\d+\.\d+(-[0-9A-Za-z.-]+)?$/.test(raw)) {
    throw new Error(`${visVersionFile} has workspace version "${raw}", which is not a version`);
  }
  // Store-facing marketing versions are numeric-only; a `-SNAPSHOT`-style
  // qualifier is a local build, so drop it rather than fail the release.
  return raw.split('-')[0];
}

/** Mirror the product version into npm metadata. Returns the version. */
export function syncPackageVersion({ quiet = false } = {}) {
  const version = visVersion();
  const text = readFileSync(packageFile, 'utf8');
  const pkg = JSON.parse(text);
  let changed = false;
  if (pkg.version !== version) {
    const next = text.replace(/^(\s*"version":\s*)"[^"]*"/m, `$1"${version}"`);
    if (JSON.parse(next).version !== version) {
      throw new Error(`could not rewrite "version" in ${packageFile}`);
    }
    writeFileSync(packageFile, next);
    changed = true;
  }

  const lockText = readFileSync(packageLockFile, 'utf8');
  const lock = JSON.parse(lockText);
  if (lock.version !== version || lock.packages?.['']?.version !== version) {
    let nextLock = lockText.replace(/^(  "version":\s*)"[^"]*"/m, `$1"${version}"`);
    nextLock = nextLock.replace(/^(      "version":\s*)"[^"]*"/m, `$1"${version}"`);
    const parsed = JSON.parse(nextLock);
    if (parsed.version !== version || parsed.packages?.['']?.version !== version) {
      throw new Error(`could not rewrite root versions in ${packageLockFile}`);
    }
    writeFileSync(packageLockFile, nextLock);
    changed = true;
  }

  if (changed && !quiet) console.log(`✓ npm version mirrors ${version} (from Cargo.toml)`);
  return version;
}

/** Read the newest release from a dated or legacy changelog heading. */
export function releaseVersion() {
  const heading = /^## (?:\[v(\d+\.\d+\.\d+)\] - \d{4}-\d{2}-\d{2}|(\d+\.\d+\.\d+))$/m.exec(readFileSync(changelogFile, 'utf8'));
  const version = heading?.[1] ?? heading?.[2];
  if (!version) throw new Error(`${changelogFile} has no release heading`);
  return version;
}

// A release whose desktop installers carry another version. The 1.0.1 release
// carries the installers of 1.0.0. Delete this entry at the next release.
const installerVersions = { '1.0.1': '1.0.0' };

/** The path of the desktop installers of `release`, without the platform suffix. */
export function installerPath(release = releaseVersion()) {
  return `releases/download/v${release}/vis-companion-${installerVersions[release] ?? release}`;
}

// The desktop install badges download the installers of the current release.
const installerLinkFiles = [join(repoRoot, 'resources', 'vis-docs', 'quickstart.md')];

/**
 * Point the desktop installer links in `files` at the newest release of CHANGELOG.md.
 * The docs site test rejects drift, so a release commit must carry them.
 */
export function syncInstallerLinks({ quiet = false, files = installerLinkFiles } = {}) {
  const version = releaseVersion();
  const path = installerPath(version);
  const link = /releases\/download\/v\d+\.\d+\.\d+\/vis-companion-\d+\.\d+\.\d+/g;
  for (const file of files) {
    const text = readFileSync(file, 'utf8');
    const next = text.replace(link, path);
    if (!next.includes(path)) {
      throw new Error(`${file} has no desktop installer link to rewrite`);
    }
    if (next !== text) {
      writeFileSync(file, next);
      if (!quiet) console.log(`✓ installer links in ${file} point to ${version}`);
    }
  }
  return version;
}

if (process.argv[1] && fileURLToPath(import.meta.url) === process.argv[1]) {
  const version = syncPackageVersion();
  syncInstallerLinks();
  console.log(version);
}
