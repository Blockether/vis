import { readFileSync } from 'node:fs';
import { defineConfig } from 'vitest/config';

export default defineConfig({
  plugins: [
    {
      name: 'workerd-wasm',
      enforce: 'pre',
      load(id) {
        if (!id.endsWith('.wasm')) return;
        const bytes = readFileSync(id, 'base64');
        return `export default new WebAssembly.Module(Buffer.from('${bytes}', 'base64'));`;
      },
    },
  ],
  test: { environment: 'node', include: ['test/**/*.test.ts'] },
});
