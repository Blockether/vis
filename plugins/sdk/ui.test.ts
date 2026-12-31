import { readdirSync } from 'node:fs';
import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
import { expect, it } from 'vitest';

const resolve = createRequire(import.meta.url).resolve;

it('provides named SDK imports to plugins outside the checkout', () => {
  expect(resolve('vis-sdk-ts/contract')).toBe(fileURLToPath(new URL('../../apps/vis-companion/src/lib/wire.generated.ts', import.meta.url)));
  for (const [name, file] of Object.entries({
    plugin: 'plugin.ts', frame: 'frame.tsx', theme: 'theme.ts', 'tsconfig.json': '../tsconfig.json',
  })) {
    expect(resolve('vis-sdk-ts/' + name)).toBe(fileURLToPath(new URL(file, import.meta.url)));
  }
  expect(() => resolve('vis-sdk-ts/kanban/server.ts')).toThrow();
});

it('exports every Companion component from its own module', () => {
  const source = new URL('../../apps/vis-companion/src/', import.meta.url);
  const folders = readdirSync(new URL('components/', source), { withFileTypes: true });
  for (const { name } of folders.filter(entry => entry.isDirectory())) {
    expect(resolve('vis-sdk-ts/components/' + name)).toBe(fileURLToPath(new URL(`components/${name}/${name}.tsx`, source)));
  }
  expect(resolve('vis-sdk-ts/lib/ui/classes')).toMatch(/classes\.ts$/);
  expect(resolve('vis-sdk-ts/lib/utils')).toMatch(/utils\.ts$/);
  expect(resolve('vis-sdk-ts/hooks/useAgentTeam')).toMatch(/useAgentTeam\.ts$/);
  expect(resolve('vis-sdk-ts/styles.css')).toMatch(/index\.css$/);
  expect(() => resolve('vis-sdk-ts/lib/utils.test')).toThrow();
  expect(() => resolve('vis-sdk-ts/scenes/Session/Session')).toThrow();
});
