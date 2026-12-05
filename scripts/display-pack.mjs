import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const script = fileURLToPath(new URL('../bin/stage-display-pack', import.meta.url));
export const displayPack = new URL('../packages/vis-display/target/pack/', import.meta.url);

export function stageDisplayPack({ verify = false } = {}) {
  const args = [script, ...(verify ? ['--verify'] : []), fileURLToPath(displayPack)];
  execFileSync(process.platform === 'win32' ? 'python' : 'python3', args, { stdio: 'inherit' });
}
