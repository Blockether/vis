import { execFileSync } from 'node:child_process';
import { mkdir, readFile, writeFile } from 'node:fs/promises';
import { fileURLToPath } from 'node:url';
import { JSDOM } from 'jsdom';
import { buildReferences } from '../vis-companion/scripts/reference-build.mjs';
import references from '../vis-companion/src/design/references.json' with { type: 'json' };

export async function buildPortal(dist) {
  const assets = await buildReferences(fileURLToPath(new URL('reference/', dist)));
  // Keep the gateway's manual CSS intact for the no-JS page. Scope the article
  // styles in the enhanced page so they cannot repaint the shared controls.
  const css = await readFile(new URL('assets/theme.css', dist), 'utf8');
  await writeFile(new URL('assets/article.css', dist),
    '@scope (.manual-content) {\n' + css.replaceAll(':root', ':scope') + '\n}');

  function attach(document, section) {
    document.documentElement.dataset.reference = section;
    const prefix = section === 'docs' ? '' : '../';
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
    const manual = section === 'docs';
    document.querySelector(manual ? '.side' : '#root').prepend(links);
    if (manual) {
      document.head.insertAdjacentHTML('beforeend', '<link rel="stylesheet" href="assets/article.css">');
    }
    const style = document.createElement('link');
    style.rel = 'stylesheet';
    style.href = prefix + 'reference/' + assets.css;
    style.dataset.referenceStyle = '';
    if (manual) style.media = 'print';
    document.head.append(style);
    const script = document.createElement('script');
    script.type = 'module';
    script.src = prefix + 'reference/' + assets[section];
    script.dataset.referenceEntry = '';
    document.body.append(script);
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
      catalog.textContent = execFileSync(process.execPath, [
        fileURLToPath(new URL('../../plugins/map/build.mjs', import.meta.url)), '--catalog',
      ], { encoding: 'utf8', maxBuffer: 4 * 1024 * 1024 });
      doc.body.append(catalog);
    }
    attach(doc, id);
    await writeFile(new URL('index.html', dir), dom.serialize());
    dom.window.close();
  }
  return document => attach(document, 'docs');
}
