import { readFileSync } from 'node:fs';
import { stripTypeScriptTypes } from 'node:module';
import { fileURLToPath } from 'node:url';
import { keys } from '../src/lib/browser-command.ts';

export const browserSource = fileURLToPath(new URL('../src/browser/vis-browser.ts', import.meta.url));

// A classic script for cooperating sites and a single expression for the native webview.
export function browserScript() {
  const source = stripTypeScriptTypes(readFileSync(browserSource, 'utf8'));
  const picker = readFileSync(new URL('../native/desktop/browser_selection.js', import.meta.url), 'utf8');
  const factory = source.replace('export function createBrowserRunner', 'function createBrowserRunner');
  return `(() => {\n${factory}\nreturn createBrowserRunner(${JSON.stringify(keys)},
${picker}
);\n})()`;
}
