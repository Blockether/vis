import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

let source;
export function sdkSource() {
  source ??= execFileSync('bash', ['bin/sdk-source'], {
    cwd: fileURLToPath(new URL('../../', import.meta.url)),
    encoding: 'utf8',
  }).trim();
  return source;
}
