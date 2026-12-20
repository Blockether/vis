#!/usr/bin/env node
// Fail on all compiler diagnostics, including functions skipped by the optimizer.
import { transformAsync } from '@babel/core';
import { readFile, stat } from 'node:fs/promises';
import { glob } from 'node:fs/promises';
import { availableParallelism } from 'node:os';
import path from 'node:path';
import process from 'node:process';
import { Worker, isMainThread, parentPort } from 'node:worker_threads';

const ROOT = path.resolve(import.meta.dirname, '..');
const failures = [];
const logger = {
  logEvent(filename, event) {
    if (event?.kind !== 'CompileError') return;
    const detail = event.detail;
    const severity = detail?.severity ?? detail?.reason ?? 'Error';
    failures.push({
      file: path.relative(ROOT, filename ?? '<unknown>'),
      severity,
      message: detail?.toString?.() ?? String(detail),
    });
  },
};

async function lintFile(file) {
  const source = await readFile(file, 'utf8');
  try {
    await transformAsync(source, {
      filename: file,
      babelrc: false,
      configFile: false,
      parserOpts: {
        plugins: file.endsWith('.tsx') ? ['typescript', 'jsx'] : ['typescript'],
        sourceType: 'module',
      },
      plugins: [['babel-plugin-react-compiler', { target: '19', logger }]],
    });
  } catch (cause) {
    failures.push({
      file: path.relative(ROOT, file),
      severity: 'Fatal',
      message: String(cause?.message ?? cause),
    });
  }
}

// Babel runs on one thread, so the files are split over worker threads.
// Each worker asks for the next file; the largest files go first, so one long file does
// not start last.
if (!isMainThread) {
  parentPort.on('message', async (file) => {
    if (file === null) {
      parentPort.postMessage({ failures });
      parentPort.close();
      return;
    }
    await lintFile(file);
    parentPort.postMessage('next');
  });
  parentPort.postMessage('next');
}

async function main() {
  const files = [];
  for await (const entry of glob('src/**/*.{ts,tsx}', { cwd: ROOT })) {
    files.push(path.join(ROOT, entry));
  }
  if (!files.length) throw new Error('No compiler inputs found');
  const sizes = new Map(await Promise.all(files.map(async (file) => [file, (await stat(file)).size])));
  const queue = [...files].sort((a, b) => sizes.get(b) - sizes.get(a));
  const lanes = Math.max(1, Math.min(availableParallelism() - 1, 8));
  await Promise.all(
    Array.from({ length: lanes }, () =>
      new Promise((resolve, reject) => {
        const worker = new Worker(new URL(import.meta.url));
        worker.on('message', (message) => {
          if (message === 'next') {
            worker.postMessage(queue.shift() ?? null);
            return;
          }
          failures.push(...message.failures);
          resolve();
        });
        worker.once('error', reject);
        worker.once('exit', (code) => code === 0 || reject(new Error(`react-compiler: worker exit ${code}`)));
      })),
  );
  failures.sort((a, b) => a.file.localeCompare(b.file));

  if (failures.length === 0) {
    console.log(`react-compiler: ${files.length} files clean`);
    process.exit(0);
  }

  for (const failure of failures) {
    console.error(`\n${failure.file} [${failure.severity}]\n${failure.message}`);
  }
  console.error(`\nreact-compiler: ${failures.length} problem(s) in ${files.length} files`);
  process.exit(1);
}

if (isMainThread) await main();
