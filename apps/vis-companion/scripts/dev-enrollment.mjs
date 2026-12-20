// Local-only entry. No dev server, production flags or persistent browser profile.
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { homedir, tmpdir } from 'node:os';
import { delimiter, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const cwd = fileURLToPath(new URL('../../../', import.meta.url));
const channel = readFileSync(join(cwd, 'rust-toolchain.toml'), 'utf8').match(/^channel = "([\d.]+)"/m)?.[1];
const home = process.env.RUSTUP_HOME || join(homedir(), '.rustup');
const pinned = join(home, 'toolchains', `${channel}-aarch64-apple-darwin`, 'bin');
const path = process.platform === 'darwin' && process.arch === 'arm64' && existsSync(join(pinned, 'cargo'))
  ? pinned + delimiter + process.env.PATH : process.env.PATH;
const scratch = mkdtempSync(join(tmpdir(), 'vis-enrollment-'));
function cargo(...args) {
  const result = spawnSync('cargo', args, {
    cwd, stdio: 'inherit',
    env: { ...process.env, PATH: path, TMPDIR: scratch, TEMP: scratch, TMP: scratch, VIS_HOME: scratch, VIS_ENROLLMENT_PREVIEW: '1' },
  });
  if (result.error) throw result.error;
  if (result.status !== 0) throw new Error('Enrollment preview failed');
}
try {
  cargo('build', '--locked', '--offline', '-p', 'vis-crypto', '--example', 'browser_join', '--release', '--target', 'wasm32-unknown-unknown');
  cargo('test', '--locked', '--offline', '-p', 'vis-gateway-server', '--features', 'identity-bootstrap',
    '--lib', 'companion_enrollment_preview', '--', '--ignored', '--nocapture');
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
