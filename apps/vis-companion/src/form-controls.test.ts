import { globSync, readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { parseModule, walk } from '../scripts/syntax.ts';

it('keeps native form fields in their shared controls', () => {
  const duplicates: string[] = [];
  for (const file of globSync('src/**/*.tsx', { exclude: ['**/*.test.*'] })) {
    const source = readFileSync(file, 'utf8');
    if (!/<(input|textarea|select)\b/.test(source)) continue;
    walk(parseModule(source, file), node => {
      if (node.type !== 'JSXOpeningElement' || node.name.type !== 'JSXIdentifier') return;
      const tag = node.name.name;
      if (tag === 'input' && ['RadioGroup', 'RangeSlider'].some(name => file === `src/components/${name}/${name}.tsx`)) return;
      if (['input', 'textarea', 'select'].includes(tag) && file !== 'src/components/Input/Input.tsx') {
        duplicates.push(`${file}: ${tag}`);
      }
    });
  }
  expect(duplicates).toEqual([]);
});
