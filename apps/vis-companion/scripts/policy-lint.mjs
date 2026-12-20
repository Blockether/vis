#!/usr/bin/env node
import { globSync, readFileSync } from 'node:fs';
import path from 'node:path';
import config from '../doctor.config.mjs';

const cwd = path.resolve(import.meta.dirname, '..');
const files = globSync([
  '*.{js,mjs,ts,mts}',
  '{src,scripts}/**/*.{js,mjs,ts,mts,tsx,jsx,css}',
  'native/**/*.{rs,swift,java,kt}',
], { cwd });
const optOut = /['"]use no (?:memo|forget)['"]/;
const directive = /\/[/\*]+\s*(?:@ts-(?:ignore|expect-error|nocheck)|(?:eslint|oxlint|stylelint|react-doctor)-disable|biome-ignore|surface-lint:\s*allow)/;
const nativeDirective = /#\s*!?\[\s*(?:cfg_attr\(.*?,\s*)?(?:allow|expect)\s*\(|@Suppress(?:Lint|Warnings)?\s*\(|swiftlint:disable/;
const failures = [];
for (const file of files) {
  const lines = readFileSync(path.join(cwd, file), 'utf8').split('\n');
  lines.forEach((line, index) => {
    if (optOut.test(line) || directive.test(line) || (file.startsWith('native/') && nativeDirective.test(line))) {
      failures.push(`${file}:${index + 1}: inline lint suppression`);
    }
  });
}

for (const pattern of config.ignore?.files ?? []) {
  const hidden = files.find(file => path.matchesGlob(file, pattern));
  if (hidden) failures.push(`doctor.config.mjs: ${pattern} hides ${hidden}`);
}
const disabled = (setting) => {
  const level = Array.isArray(setting) ? setting[0] : setting;
  return level === 'off' || level === 0 || level === false;
};
if (config.ignore?.overrides?.length || Object.values(config.rules ?? {}).some(disabled)) {
  failures.push('doctor.config.mjs: lint rules must apply across the project');
}
if (!files.length) throw new Error('No lint inputs found');
if (failures.length) {
  console.error(failures.join('\n'));
  process.exitCode = 1;
} else {
  console.log(`policy-lint: ${files.length} files checked, no suppressions`);
}
