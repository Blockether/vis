#!/usr/bin/env node
// Fail on all compiler diagnostics, including functions skipped by the optimizer.
import { transformAsync } from '@babel/core';
import { createHash } from 'node:crypto';
import { glob, mkdir, readFile, rename, writeFile } from 'node:fs/promises';
import { createRequire } from 'node:module';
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

// The files that were clean before, by content. The compiler reads one file at a time, so
// a file with the same path, content, compiler and version of this script stays clean.
const CLEAN = path.join(ROOT, 'node_modules/.cache/react-compiler-lint.json');

async function toolKey() {
  const require = createRequire(import.meta.url);
  const versions = ['@babel/core', 'babel-plugin-react-compiler'].map((name) => require(`${name}/package.json`).version);
  return [process.version, ...versions, await readFile(import.meta.filename, 'utf8')].join('\0');
}

async function readClean() {
  try {
    return new Set(JSON.parse(await readFile(CLEAN, 'utf8')));
  } catch {
    return new Set();
  }
}

async function saveClean(keys) {
  const staged = `${CLEAN}.${process.pid}`;
  try {
    await mkdir(path.dirname(CLEAN), { recursive: true });
    await writeFile(staged, JSON.stringify(keys));
    await rename(staged, CLEAN);
  } catch {
    // Without the cache the next run is slower, not wrong.
  }
}

async function main() {
  const files = [];
  for await (const entry of glob('src/**/*.{ts,tsx}', { cwd: ROOT })) {
    files.push(path.join(ROOT, entry));
  }
  if (!files.length) throw new Error('No compiler inputs found');
  const [tool, clean] = await Promise.all([toolKey(), readClean()]);
  const sizes = new Map();
  const keys = new Map(
    await Promise.all(
      files.map(async (file) => {
        const source = await readFile(file);
        sizes.set(file, source.length);
        return [file, createHash('sha256').update(`${tool}\0${file}\0`).update(source).digest('hex')];
      }),
    ),
  );
  const queue = files.filter((file) => !clean.has(keys.get(file))).sort((a, b) => sizes.get(b) - sizes.get(a));
  const lanes = Math.max(1, Math.min(availableParallelism() - 1, 8, queue.length));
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
  const failed = new Set(failures.map(({ file }) => path.resolve(ROOT, file)));
  // A failure without a known file could belong to any of them.
  if ([...failed].every((file) => keys.has(file))) {
    await saveClean(files.filter((file) => !failed.has(file)).map((file) => keys.get(file)));
  }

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
