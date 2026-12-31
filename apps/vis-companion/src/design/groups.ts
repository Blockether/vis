import { lazy, type ComponentType } from 'react';
import examples from 'virtual:vis-examples';
import { role } from './designIndex';

/** The sections of the page, in order. An example names its own: `export const group = 'Controls'`. */
export const groups = [
  'Controls', 'Overlays', 'Feedback', 'Text', 'Composer', 'Transcript', 'Sessions', 'Files and media', 'Canvas', 'Browser',
  'Settings', 'Spaces',
] as const;

const modules = import.meta.glob<{ default: ComponentType }>('../components/*/*.example.tsx');
export const variables = new Map(examples.map(item => [item.name, item.variables]));
export const sections = groups.map(name => ({
  name,
  demos: examples.filter(item => item.group === name).map(({ name }) => ({
    id: role(name), label: name, Demo: lazy(modules[`../components/${name}/${name}.example.tsx`]),
  })),
})).filter(section => section.demos.length);
