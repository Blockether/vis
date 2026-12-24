import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { auditCargoBuild, checkDesktopPake, patchPakeRunner, requireCargoEvidence, setsTarget } from './desktop-license.mjs';

let cwd;
beforeEach(() => {
  cwd = mkdtempSync(join(tmpdir(), 'vis-desktop-test-'));
  writeFileSync(join(cwd, 'Cargo.toml'), '[package]');
  writeFileSync(join(cwd, 'Cargo.lock'), 'resolved');
});
afterEach(() => rmSync(cwd, { force: true, recursive: true }));

function fixture(license = 'MIT') {
  const root = 'pake 3.15.7';
  const metadata = {
    workspace_root: cwd,
    resolve: { root, nodes: [{ id: root, deps: [], features: ['cli-build', 'custom-protocol'] }] },
    packages: [{ id: root, manifest_path: join(cwd, 'Cargo.toml'), license }],
  };
  return {
    cwd,
    evidenceDir: cwd,
    run: vi.fn((_command, _args) => ({ status: 0, stdout: JSON.stringify(metadata) })),
  };
}

const arm = ['--features', 'cli-build,custom-protocol', '--release', '--target', 'aarch64-apple-darwin'];
const x64 = [...arm.slice(0, -1), 'x86_64-apple-darwin'];

describe('Pake Cargo license evidence', () => {
  it('audits each universal slice with the exact build features and locks the compile', async () => {
    const options = fixture();
    await auditCargoBuild(arm, options);
    expect(() => requireCargoEvidence(cwd, ['aarch64-apple-darwin', 'x86_64-apple-darwin'])).toThrow('x86_64-apple-darwin');
    await auditCargoBuild(x64, options);
    requireCargoEvidence(cwd, ['aarch64-apple-darwin', 'x86_64-apple-darwin']);
    expect(options.run.mock.calls.map(([command, args]) => [command, args])).toEqual(
      [arm, x64].flatMap((args) => {
        const metadata = ['metadata', '--format-version', '1', '--filter-platform', args.at(-1), ...args.slice(0, 2)];
        return [
          ['cargo', metadata],
          ['cargo', [...metadata, '--locked']],
          ['cargo', ['build', ...args, '--locked']],
        ];
      }),
    );
  });

  it('refuses unsupported Cargo flags, even before reading the graph', async () => {
    const options = fixture();
    await expect(auditCargoBuild([...arm, '--manifest-path', 'other'], options)).rejects.toThrow('--manifest-path');
    expect(options.run).not.toHaveBeenCalled();
  });

  it('accepts the --bins flag that Tauri passes on Linux', async () => {
    const options = fixture();
    await auditCargoBuild(['--bins', ...arm], options);
    expect(options.run.mock.calls.at(-1)[1]).toEqual(['build', '--bins', ...arm, '--locked']);
  });

  it('does not compile or mark a graph rejected by policy', async () => {
    const options = fixture('GPL-3.0-or-later');
    await expect(auditCargoBuild(arm, options)).rejects.toThrow('GPL-3.0-or-later');
    expect(options.run.mock.calls.map(([, [command]]) => command)).toEqual(['metadata', 'metadata']);
    expect(() => requireCargoEvidence(cwd, ['aarch64-apple-darwin'])).toThrow();
  });

  it('does not reuse a receipt when an AppImage retry fails', async () => {
    const options = fixture();
    await auditCargoBuild(arm, options);
    options.run.mockReturnValueOnce({ status: 1 });
    await expect(auditCargoBuild(arm, options)).rejects.toThrow('failed');
    expect(() => requireCargoEvidence(cwd, ['aarch64-apple-darwin'])).toThrow();
  });

  it('rejects unknown implicit targets and honors the Cargo host default', async () => {
    const options = fixture();
    const args = arm.slice(0, -2);
    await expect(auditCargoBuild(args, { ...options, env: { CARGO_BUILD_TARGET: 'custom' } })).rejects.toThrow('implicit');
    expect(options.run).not.toHaveBeenCalled();
    options.run.mockReturnValueOnce({ status: 0, stdout: 'host: x86_64-unknown-linux-gnu\n' });
    await auditCargoBuild(args, { ...options, env: { CARGO_HOME: cwd } });
    requireCargoEvidence(cwd, ['x86_64-unknown-linux-gnu']);
    expect(options.run.mock.calls.at(-1)[1]).toEqual(['build', ...args, '--locked']);
  });

  it('keeps the host default beside a Cargo config that cannot set the target', async () => {
    const options = fixture();
    const args = arm.slice(0, -2);
    mkdirSync(join(cwd, '.cargo'));
    writeFileSync(join(cwd, '.cargo/config.toml'), '[env]\nLIBSQLITE3_FLAGS = "-DSQLITE_DQS=0" # target = "x"\n');
    options.run.mockReturnValueOnce({ status: 0, stdout: 'host: x86_64-unknown-linux-gnu\n' });
    await auditCargoBuild(args, { ...options, env: { CARGO_HOME: cwd } });
    requireCargoEvidence(cwd, ['x86_64-unknown-linux-gnu']);
    writeFileSync(join(cwd, '.cargo/config.toml'), '[build]\ntarget = "aarch64-unknown-linux-gnu"\n');
    await expect(auditCargoBuild(args, { ...options, env: { CARGO_HOME: cwd } })).rejects.toThrow('implicit');
  });

  it('finds every way a Cargo config can name the build target', () => {
    for (const source of ['[build]\ntarget = "x"', '[ build ]\n"target"="x"', 'build.target = "x"', 'build = { target = "x" }', 'include = "other.toml"']) {
      expect(setsTarget(source), source).toBe(true);
    }
    for (const source of ['[env]\nA = "1"', '[build]\njobs = 4', '[target.x86_64-unknown-linux-gnu]\nlinker = "cc"', '# build.target = "x"']) {
      expect(setsTarget(source), source).toBe(false);
    }
  });

  it('fails if the lock changes during compilation', async () => {
    const options = fixture();
    const successful = options.run.getMockImplementation();
    options.run.mockImplementation((command, args) => {
      if (args[0] === 'build') writeFileSync(join(cwd, 'Cargo.lock'), 'changed');
      return successful(command, args);
    });
    await expect(auditCargoBuild(arm, options)).rejects.toThrow('Cargo.lock or Cargo.toml changed');
    expect(() => requireCargoEvidence(cwd, ['aarch64-apple-darwin'])).toThrow();
  });

  it('rejects a missing lock before calling Cargo', async () => {
    const options = fixture();
    rmSync(join(cwd, 'Cargo.lock'));
    await expect(auditCargoBuild(arm, options)).rejects.toThrow('Cargo.lock');
    expect(options.run).not.toHaveBeenCalled();
  });

  it('rejects missing resolved graph data', async () => {
    const options = fixture();
    options.run.mockImplementationOnce(() => ({ status: 0 })).mockImplementationOnce(() => ({ status: 0, stdout: '{}' }));
    await expect(auditCargoBuild(arm, options)).rejects.toThrow();
    expect(() => requireCargoEvidence(cwd, ['aarch64-apple-darwin'])).toThrow();
    expect(readFileSync(join(cwd, 'Cargo.lock'), 'utf8')).toBe('resolved');
  });

  it('requires exactly one of each pinned Pake hook and prevents the nested install', () => {
    const hook = '    await fsExtra.outputJSON(configJsonPath, tauriConf2, { spaces: 4 });';
    const cache = 'let packageManagerCache = null;';
    const install = [
      'await shellExec(getInstallCommand(packageManager, useCnMirror), timeout, {',
      '                ...buildEnv,',
      "                CI: 'true',",
      '            });',
    ].join('\n');
    const patched = patchPakeRunner([cache, install, hook].join('\n'));
    expect(patched).toContain('tauriConf2.build.runner');
    expect(patched).toContain("let packageManagerCache = 'npm';");
    expect(patched).not.toContain('shellExec(getInstallCommand');
    expect(() => patchPakeRunner([cache, install, hook, hook].join('\n'))).toThrow('Pake build hook changed');
    expect(() => patchPakeRunner([cache, hook].join('\n'))).toThrow('Pake build hook changed');
  });

  it('rejects missing and pre-v3 Pake npm locks through the release gate', () => {
    const path = join(cwd, 'package-lock.json');
    expect(() => checkDesktopPake(cwd)).toThrow('missing npm v3 lock');
    writeFileSync(path, JSON.stringify({ lockfileVersion: 2, packages: { 'node_modules/pake-cli': {} } }));
    expect(() => checkDesktopPake(cwd)).toThrow('missing npm v3 lock');
  });
});
