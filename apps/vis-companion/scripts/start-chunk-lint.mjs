#!/usr/bin/env node
// Start chunk lint: the session list must paint before the chat engine loads.
//
// One static import on the way from `main.tsx` puts the chat, Mermaid, KaTeX and
// Prism (2.2 MB) into the start chunk, and each launch then waits for them.
// Load such a screen with `splitScreen` and warm it after the list is up.
import path from 'node:path';
import { startPaths } from './start-imports.mjs';

const CHAT_ENGINE = ['scenes/ChatContent/ChatContent.tsx', 'pele', 'katex', 'prismjs', 'react-markdown'];

const paths = startPaths('main.tsx', path.resolve(import.meta.dirname, '../src'));
const failures = CHAT_ENGINE.flatMap((part) => {
  const [, trail] = [...paths].find(([file]) => file === part || file.startsWith(`${part}/`)) ?? [];
  return trail ? [`${part}: ${trail.join(' > ')}`] : [];
});
if (failures.length) {
  console.error(failures.join('\n'));
  console.error('\nstart-chunk-lint: the start chunk loads the chat engine. Use `splitScreen` on this path.');
  process.exitCode = 1;
} else {
  console.log(`start-chunk-lint: ${paths.size} modules at start, no chat engine`);
}
