import { resolve } from 'node:path';
import react from '@vitejs/plugin-react';
import { defineConfig } from 'vitest/config';

import pkg from './package.json' with { type: 'json' };
import { companionBuildInfo } from './scripts/build-info.ts';
import { REACT_COMPILER } from './scripts/react-compiler.ts';

const buildInfo = companionBuildInfo();

// Deliberately NOT an extension of `vite.config.ts`: the app config exists to
// build a browser bundle (Tailwind, the dev gateway proxy), and none of that
// helps these suites, which run in node and jsdom. The React Compiler does:
// a value that it caches too long is a bug only in compiled code.
export default defineConfig({
  // `compat.ts` reads the release string the app build injects; the tests need
  // the SAME source of truth, not a hand-written stand-in.
  resolve: { alias: { '@': resolve(import.meta.dirname, 'src') } },
  define: {
    __VIS_APP_VERSION__: JSON.stringify(pkg.version),
    __VIS_APP_BUILD_NUMBER__: JSON.stringify(buildInfo.buildNumber),
    __VIS_APP_BUILD_COMMIT__: JSON.stringify(buildInfo.commit),
  },
  test: {
    // Leave half of the cores to the editor, the gateway and other sessions.
    maxWorkers: '50%',
    // A `findBy*` may wait five seconds (`src/test-setup.ts`), and a test on a
    // busy machine can need many times its usual time.
    testTimeout: 60_000,
    projects: [
      {
        extends: true,
        plugins: [react({ compiler: REACT_COMPILER })],
        test: {
          name: 'unit',
          css: { include: /\.css\?raw/ },
          // Pure logic modules only. Anything needing a DOM says so per file
          // with a `@vitest-environment` docblock rather than slowing every run.
          environment: 'node',
          include: ['src/**/*.test.ts', 'src/**/*.test.tsx'],
          // Testing Library's matchers and its unmount-between-tests. The setup
          // no-ops under node, so pure logic pays nothing for it.
          setupFiles: ['./src/test-setup.ts'],
          // A VM context per file rather than a worker per file: the same isolation
          // without starting a worker for each one. `vmThreads` would hold every
          // context in one heap.
          pool: 'vmForks',
        },
      },
      {
        extends: true,
        test: {
          name: 'scripts',
          environment: 'node',
          include: ['scripts/**/*.test.mjs'],
          setupFiles: ['./src/test-setup.ts'],
          // Some of these drive the real toolchain, and Rolldown's native binding
          // refuses objects handed to it from a `node:vm` realm: a real process each.
          pool: 'forks',
        },
      },
    ],
  },
});
