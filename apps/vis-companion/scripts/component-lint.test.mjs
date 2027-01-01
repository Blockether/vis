import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { afterEach, beforeEach, expect, it } from 'vitest';
import { componentCheck, componentFaults } from './component-lint.ts';

let root;

function write(file, text) {
  mkdirSync(path.dirname(path.join(root, file)), { recursive: true });
  writeFileSync(path.join(root, file), text);
}

const EXAMPLE = `
  import { Example } from '@/design/Example';
  import { Chip } from './Chip';
  export const group = 'Controls';
  export default function ChipExample() { return <Example component="Chip"><Chip /></Example>; }
`;

beforeEach(() => {
  root = mkdtempSync(path.join(tmpdir(), 'component-lint-'));
  write('src/design/groups.ts', "export const groups = ['Controls'] as const;");
  write('src/components.css', "@import './components/Chip/Chip.css';\n");
  write('src/components/Chip/Chip.tsx', "import type { Client } from '@/lib/gateway';\nexport function Chip() { return <i />; }");
  write('src/components/Chip/index.ts', "export * from './Chip';");
  write('src/components/Chip/Chip.css', '.chip { color: red; }');
  write('src/components/Chip/Chip.example.tsx', EXAMPLE);
  write('src/scenes/Home/Home.tsx', "import { Chip } from '@/components/Chip';\nexport function Home() { return <Chip />; }");
});
afterEach(() => rmSync(root, { recursive: true }));

it('accepts a component with its example and its style sheet', () => {
  expect(componentFaults(root)).toEqual([]);
});

it('finds a component that the design system does not show', () => {
  write('src/components/Badge/index.ts', "export * from './Badge';");
  write('src/components/Badge/Badge.tsx', 'export function Badge() { return <b />; }');
  expect(componentFaults(root)).toEqual(['src/components/Badge: Badge.example.tsx is missing. The design system must show each component.']);
});

it.each([
  ['no default export', EXAMPLE.replace('export default ', ''), 'Export the example as default.'],
  ['an unknown group', EXAMPLE.replace("'Controls'", "'Other'"), 'Export a group of src/design/groups.ts.'],
  ['another name', EXAMPLE.replace('component="Chip"', 'component="Badge"'), 'Give Example component="Chip".'],
  ['another component', EXAMPLE.replace("import { Chip } from './Chip';", ''), 'Draw something of ./Chip.'],
])('finds an example with %s', (_, example, fault) => {
  write('src/components/Chip/Chip.example.tsx', example);
  expect(componentFaults(root)).toEqual([`src/components/Chip/Chip.example.tsx: ${fault}`]);
});

it('keeps another component out of a folder and allows the parts of its own', () => {
  const badge = text => {
    write('src/components/Badge/index.ts', "export * from './Badge';");
    write('src/components/Badge/Badge.tsx', text);
    write('src/components/Badge/Badge.example.tsx', EXAMPLE.replaceAll('Chip', 'Badge'));
    return componentFaults(root);
  };
  const fault = ['src/components/Badge/Badge.tsx: Export Badge. A file of other components needs a folder for each of them.'];
  expect(badge('export type Badge = string;\nexport function Pager() { return <b />; }')).toEqual(fault);
  expect(badge('export function BadgeRow() { return <b />; }\nexport const Pager = () => <b />;')).toEqual(fault);
  expect(badge('export function BadgeRow() { return <b />; }\nexport const BadgeMark = () => <b />;')).toEqual([]);
  expect(badge('function Badge() { return <b />; }\nfunction Mark() { return <i />; }\nexport { Badge, Mark };')).toEqual([]);
});

it('keeps each folder to one component and React code in the folders', () => {
  write('src/components/Loose.tsx', 'export function Loose() { return <i />; }');
  write('src/components/Empty/other.ts', 'export {};');
  write('src/lib/Hidden.tsx', 'export function Hidden() { return <i />; }');
  expect(componentFaults(root).sort()).toEqual([
    'src/components/Empty: Empty.tsx is missing.',
    'src/components/Loose.tsx: Put it in the folder of its component.',
    'src/lib/Hidden.tsx: A React component lives in src/components/ or src/scenes/.',
  ]);
});

it('keeps scenes, gateways, examples and style imports out of a component', () => {
  write('src/components/Chip/Chip.tsx', `
    import { Home } from '@/scenes/Home/Home';
    import { connect } from '@/lib/gateway';
    import { Example } from '@/design/Example';
    import './Chip.css';
    export function Chip() { return <Home />; }
  `);
  expect(componentFaults(root)).toEqual([
    'src/components/Chip/Chip.tsx: A component cannot use the scene Home/Home. Take it by props, or make this a scene.',
    'src/components/Chip/Chip.tsx: A component cannot use lib/gateway. Take the data by props, or make this a scene.',
    'src/components/Chip/Chip.tsx: design/Example belongs to examples and tests.',
    'src/components/Chip/Chip.tsx: src/components.css imports the style sheets.',
  ]);
});

it('names each style sheet once, in order', () => {
  write('src/components/Chip/extra.css', '');
  write('src/scenes/Home/Home.css', '');
  write('src/components.css', "@import './components/Gone/Gone.css';\n@import './components/Chip/Chip.css';\n");
  expect(componentFaults(root)).toEqual([
    'src/components/Chip/extra.css: A component has one style sheet, Chip.css.',
    'src/scenes/Home/Home.css: Import it in src/components.css.',
    'src/components.css: Keep the list sorted, each sheet once.',
    'src/components.css: src/components/Gone/Gone.css is missing.',
  ]);
});

it('runs in a build, not in the dev server', () => {
  expect(componentCheck().apply).toBe('build');
});

it('requires a public entry and rejects repeated component names in imports', () => {
  rmSync(path.join(root, 'src/components/Chip/index.ts'), { force: true });
  write('src/scenes/Home/Home.tsx', "import { Chip } from '@/components/Chip/" + "Chip';");
  expect(componentFaults(root).sort()).toEqual([
    'src/components/Chip: index.ts is missing.',
    'src/scenes/Home/Home.tsx: Import @/components/Chip from its folder.',
  ]);
});
