import type { ComponentType } from 'react';

/** The sections of the page, in order. An example names its own: `export const group = 'Controls'`. */
export const groups = [
  'Controls', 'Overlays', 'Feedback', 'Text', 'Composer', 'Transcript', 'Sessions', 'Files and media', 'Canvas', 'Browser',
  'Settings', 'Spaces',
] as const;

type Demo = { default: ComponentType; group: typeof groups[number] };

// `scripts/component-lint.mjs` keeps this complete: each folder of components has its example.
const demos = Object.entries(import.meta.glob<Demo>('../components/*/*.example.tsx', { eager: true }));

export const sections = groups.map(name => ({
  name, demos: demos.filter(([, demo]) => demo.group === name).map(([path, demo]) => ({ path, Demo: demo.default })),
})).filter(section => section.demos.length);
