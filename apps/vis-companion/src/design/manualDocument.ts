import { createElement, type ComponentProps } from 'react';
import type { Entry, ReferencePage } from './DesignLayout';
import { Manual } from './Manual';

export function manualDocument(source: ParentNode, path: string, article: ComponentProps<typeof Manual>, hash = ''): ReferencePage {
  const entries: Entry[] = [];
  let group = '';
  for (const node of source.querySelectorAll<HTMLElement>(
    '.nav .nav-sec, .nav .nav-grp > summary, .nav a, nav[aria-label="Manual sections"] :is(h2, a)',
  )) {
    const label = node.textContent.trim();
    const href = node.getAttribute('href');
    if (href) entries.push({ href, id: href, label, group, keywords: label.toLowerCase() });
    else group = label;
  }
  const file = path.split('/').pop() || 'index.html';
  const current = entries.find(entry => entry.id === file + hash)?.id
    ?? entries.find(entry => entry.id.split('#')[0] === file)?.id ?? '';
  return {
    section: 'docs', path, title: source.querySelector('title')?.textContent, navigation: 'Docs navigation',
    sections: 'Manual sections', entries, current, children: createElement(Manual, { key: path, ...article }),
  };
}
