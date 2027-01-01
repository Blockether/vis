import { join } from 'node:path';
import { build } from 'vite';

export async function buildManualStart(repoRoot: string, out: string) {
  await build({
    root: repoRoot, configFile: false, publicDir: false, envFile: false, logLevel: 'error',
    build: {
      outDir: out, emptyOutDir: false,
      lib: {
        entry: join(repoRoot, 'apps/vis-companion/src/design/manualStart.ts'),
        formats: ['iife'], name: 'manualStart', fileName: () => 'manual-start.js',
      },
    },
  });
}
