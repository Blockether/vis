import { readCatalog } from '../../plugins/map/catalog.mjs';
import { mkdir, writeFile } from 'node:fs/promises';
import { fileURLToPath } from 'node:url';
import { JSDOM } from 'jsdom';
import { buildReferences } from '../vis-companion/scripts/reference-build.mjs';
import { manualHead } from './manual.ts';
import references from '../vis-companion/src/design/references.json' with { type: 'json' };

export async function buildPortal(dist) {
  const assets = await buildReferences(fileURLToPath(new URL('reference/', dist)));
  function attach(document, section, file) {
    document.documentElement.dataset.reference = section;
    const prefix = section === 'docs' ? '' : '../';
    const manual = section === 'docs';
    if (manual) {
      assets.prerender(document, file, '/vis-cut-48.png');
    } else {
      const links = document.createElement('nav');
      links.dataset.referenceLinks = '';
      links.setAttribute('aria-label', 'Vis references');
      for (const { id, title, path } of references) {
        const link = document.createElement('a');
        link.textContent = title;
        link.href = path;
        if (id === section) link.setAttribute('aria-current', 'page');
        links.append(link);
      }
      document.querySelector('#root').prepend(links);
    }
    document.head.insertAdjacentHTML('beforeend', manual
      ? manualHead
      : '<link rel="stylesheet" href="../assets/fonts/faces.css">');
    const style = document.createElement('link');
    style.rel = 'stylesheet';
    style.href = prefix + 'reference/' + assets.css;
    style.dataset.referenceStyle = '';
    document.head.append(style);
    const script = document.createElement('script');
    script.type = 'module';
    script.src = prefix + 'reference/' + assets.portal;
    script.dataset.referenceEntry = '';
    document.head.append(script);
  }

  for (const { id, title } of references) {
    if (id === 'docs') continue;
    const dir = new URL(id + '/', dist);
    await mkdir(dir, { recursive: true });
    const dom = new JSDOM('<!doctype html><html lang="en"><head><meta charset="utf-8">' +
      '<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">' +
      '<link rel="icon" href="/vis-cut-32.png"></head><body><div id="root"></div></body></html>');
    const doc = dom.window.document;
    doc.title = title;
    if (id === 'sdk') {
      const catalog = doc.createElement('script');
      catalog.id = 'catalog';
      catalog.type = 'application/json';
      catalog.textContent = readCatalog().catalogJson;
      doc.body.append(catalog);
    }
    attach(doc, id);
    await writeFile(new URL('index.html', dir), dom.serialize());
    dom.window.close();
  }
  return (document, file) => attach(document, 'docs', file);
}
