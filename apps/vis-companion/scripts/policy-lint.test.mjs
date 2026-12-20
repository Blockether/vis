import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { expect, it } from 'vitest';

it('rejects inline opt-outs and rule overrides even in tests and scripts', () => {
  const root = mkdtempSync(path.join(tmpdir(), 'vis-policy-'));
  try {
    mkdirSync(path.join(root, 'scripts'));
    mkdirSync(path.join(root, 'src'));
    const script = path.join(root, 'scripts/policy-lint.mjs');
    copyFileSync(new URL('./policy-lint.mjs', import.meta.url), script);
    const check = () => spawnSync(process.execPath, [script], { encoding: 'utf8' });
    const config = path.join(root, 'doctor.config.mjs');
    writeFileSync(config, 'export default {};');
    expect(check().status).toBe(0);
    writeFileSync(config, 'export default { rules: { example: "off" } };');
    expect(check().status).toBe(1);
    writeFileSync(config, 'export default { ignore: { files: ["scripts/**"] } };');
    expect(check().status).toBe(1);
    writeFileSync(config, 'export default { ignore: { overrides: [{}] } };');
    expect(check().status).toBe(1);
    writeFileSync(config, 'export default {};');
    writeFileSync(path.join(root, 'src/example.test.ts'), [
      '// ' + '@ts-expect-error',
      '/* ' + 'eslint-disable */',
      JSON.stringify(['use', 'no', 'memo'].join(' ')),
    ].join('\n'));
    writeFileSync(path.join(root, 'scripts/example.mjs'), '// ' + 'oxlint-disable');
    mkdirSync(path.join(root, 'native'));
    writeFileSync(path.join(root, 'native/example.rs'), '#[cfg_attr(not(windows), allow(dead_code))]');
    const result = check();
    expect(result.status).toBe(1);
    expect(result.stderr.match(/inline lint suppression/g)).toHaveLength(5);
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});
