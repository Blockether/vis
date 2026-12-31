import { manualHref } from './reference';
import references from './references.json';
import { directory } from './sdkDirectory';
import type { Catalog } from './SdkCatalog';

export type Reference = 'docs' | 'sdk' | 'design';
export type Entry = { href?: string; id: string; label: string; group: string; keywords: string; topics?: string[] };
type ManualPage = { title: string; section: string; heading: string; href: string; text: string };
type Index = { docs?: Entry[]; sdk?: Entry[]; design: Entry[] };

export async function manualEntries() {
  const response = await fetch(manualHref('assets/search.json'));
  if (!response.ok) throw Error('Docs index unavailable');
  const { pages }: { pages: ManualPage[] } = await response.json();
  return pages.map(({ title, section, heading, href, text }) => ({
    id: href, href, group: section, label: heading && heading !== title ? title + ' · ' + heading : title,
    keywords: [title, section, heading, href, text].join(' ').toLowerCase(),
  }));
}

let catalog: Promise<Catalog> | undefined;
export function invalidateCatalog() {
  catalog = undefined;
  document.getElementById('catalog')?.remove();
}

export function pluginCatalog(): Promise<Catalog> {
  if (!catalog) {
    const next = readCatalog();
    catalog = next;
    void next.catch(() => { if (catalog === next) catalog = undefined; });
  }
  return catalog;
}

async function readCatalog(): Promise<Catalog> {
  const embedded = document.getElementById('catalog');
  if (embedded) return JSON.parse(embedded.textContent);
  const response = await fetch('/sdk/');
  if (!response.ok) throw Error('SDK index unavailable');
  const html = new DOMParser().parseFromString(await response.text(), 'text/html');
  return JSON.parse(html.getElementById('catalog')!.textContent);
}

export async function pluginEntries() {
  const db = await pluginCatalog();
  return [...directory(db, 'Plugin API').values(), ...directory(db, 'HTTP').values()].map(page => page.entry);
}

export function matches(entries: Entry[], term: string) {
  const topic = entries.filter(entry => entry.topics?.includes(term));
  if (topic.length) return topic;
  const words = term.split(/\s+/);
  return entries.filter(entry => words.every(word => entry.keywords.includes(word)));
}

export function results(index: Index, term: string, section: Reference, theme: string) {
  const suffix = '?theme=' + encodeURIComponent(theme);
  const score = (entry: Entry) => {
    const label = entry.label.toLowerCase();
    return label === term ? 0 : label.startsWith(term) ? 1 : label.includes(term) ? 2 : 3;
  };
  return references.map(({ id, title, path }) => {
    const source = id === 'sdk' ? index.sdk : id === 'docs' ? index.docs : index.design;
    const rows = matches(source ?? [], term).sort((a, b) => score(a) - score(b));
    return { id, title, path, rows };
  }).filter(group => group.rows.length).sort((a, b) => score(a.rows[0]) - score(b.rows[0]))
    .flatMap(({ id, title, path, rows }) => rows.map(entry => {
      const [file, hash] = entry.id.split('#');
      const href = id === 'docs' ? manualHref(file) + suffix + (hash ? '#' + hash : '')
        : (id === section ? '' : path + suffix) + '#' + entry.id;
      return { ...entry, href, group: title, id: id === section ? entry.id : id + ':' + entry.id };
    }));
}
