import { readFileSync, writeFileSync } from 'node:fs';
import { basename } from 'node:path';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { installerPath, syncInstallerLinks, visVersion } from './version.mjs';

vi.mock('node:fs', () => ({ readFileSync: vi.fn(), writeFileSync: vi.fn() }));

beforeEach(() => vi.clearAllMocks());
afterEach(() => vi.unstubAllEnvs());

const cargo = '[workspace]\nresolver = "3"\n\n[workspace.package]\nversion = "1.2.4-dev"\n';
const changelog = (v) => `# Changelog\n\n## Unreleased\n\n## ${v}\n\n- A change.\n\n## 0.9.0\n`;

function sourceText(text, release = '1.2.3') {
  readFileSync.mockImplementation((file) => {
    if (basename(file) === 'Cargo.toml') return cargo;
    if (basename(file) === 'CHANGELOG.md') return changelog(release);
    return text;
  });
}

describe('product version', () => {
  it('takes the version of a release build from its tag', () => {
    sourceText('');
    vi.stubEnv('VIS_RELEASE_VERSION', '2.0.1');
    expect(visVersion()).toBe('2.0.1');
  });

  it('refuses a release version that is not X.Y.Z', () => {
    sourceText('');
    vi.stubEnv('VIS_RELEASE_VERSION', 'v2.0.1');
    expect(() => visVersion()).toThrow(/not a release version/);
  });

  it('uses the workspace version without a release version', () => {
    sourceText('');
    vi.stubEnv('VIS_RELEASE_VERSION', '');
    expect(visVersion()).toBe('1.2.4');
  });
});

describe('installer link mirroring', () => {
  const link = (v, asset = v) => `https://github.com/Blockether/vis/releases/download/v${v}/vis-companion-${asset}-windows-x64.msi`;
  const readme = (v, asset = v) => `[Windows](${link(v, asset)})\n<a href="${link(v, asset)}">x</a>\n[latest](https://github.com/Blockether/vis/releases/latest)\n`;

  it('points every desktop installer link at the newest release of the changelog', () => {
    sourceText(readme('0.1.0'), '[v1.2.3] - 2026-12-08');
    expect(syncInstallerLinks({ quiet: true, files: ['/repo/README.md'] })).toBe('1.2.3');
    expect(writeFileSync).toHaveBeenCalledExactlyOnceWith('/repo/README.md', readme('1.2.3'));
  });

  it('keeps the installer name of a release that carries older installers', () => {
    sourceText(readme('1.0.0'), '1.0.1');
    expect(installerPath('1.0.1')).toBe('releases/download/v1.0.1/vis-companion-1.0.0');
    expect(syncInstallerLinks({ quiet: true, files: ['/repo/README.md'] })).toBe('1.0.1');
    expect(writeFileSync).toHaveBeenCalledExactlyOnceWith('/repo/README.md', readme('1.0.1', '1.0.0'));
  });

  it('does not write links that already point to the release', () => {
    sourceText(readme('1.2.3'));
    expect(syncInstallerLinks({ quiet: true, files: ['/repo/README.md'] })).toBe('1.2.3');
    expect(writeFileSync).not.toHaveBeenCalled();
  });

  it('rejects a file without an installer link', () => {
    sourceText('No installers here.\n');
    expect(() => syncInstallerLinks({ quiet: true, files: ['/repo/index.md'] })).toThrow(/no desktop installer link/);
    expect(writeFileSync).not.toHaveBeenCalled();
  });
});
