import { useLayoutEffect, useRef, useState } from 'react';
import { createPortal } from 'react-dom';
import { Button } from '@/components/Button/Button';
import { listProps, markerColumn } from '@/components/Markdown/list';
import { createRoot } from 'react-dom/client';
import { normalizeThemePref } from '@/lib/storage';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import { DesignLayout, type Entry } from './DesignLayout';
import '../index.css';

// vis-manual owns the HTML, anchors and search index. Move the original nodes so
// the language selectors and gallery keep their listeners.
const article = document.querySelector<HTMLElement>('article.content')!;
const search = document.querySelector<HTMLElement>('.search[data-index]')!;
const toc = document.querySelector<HTMLElement>('aside.toc');
const footer = document.querySelector<HTMLElement>('.foot');
const examples = Array.from(article.querySelectorAll<HTMLElement>('.code-example'));
for (const list of article.querySelectorAll('ul, ol')) {
  const { role, className } = listProps();
  list.setAttribute('role', role);
  list.classList.add(...className.split(' '));
  if (list instanceof HTMLOListElement) {
    list.style.setProperty('--marker-column', markerColumn(list.start, list.childElementCount));
  }
}
const entries: Entry[] = [];
let group = '';
for (const node of document.querySelectorAll<HTMLElement>('.nav .nav-sec, .nav .nav-grp > summary, .nav a')) {
  const label = node.textContent.trim();
  if (node instanceof HTMLAnchorElement) {
    const href = node.getAttribute('href')!;
    entries.push({ href, id: href, label, group, keywords: label.toLowerCase() });
  } else group = label;
}

function selected() {
  const file = location.pathname.split('/').pop() || 'index.html';
  const exact = file + location.hash;
  return entries.find(entry => entry.id === exact)?.id ?? entries.find(entry => entry.id.split('#')[0] === file)?.id ?? '';
}

function Manual({ initial }: { initial: string }) {
  const main = useRef<HTMLElement>(null);
  const content = useRef<HTMLDivElement>(null);
  const side = useRef<HTMLDivElement>(null);
  const [current, setCurrent] = useState(selected);
  useLayoutEffect(() => {
    const page = content.current!;
    page.append(article);
    if (toc && toc.children.length > 1) side.current!.append(toc);
    if (footer) page.append(footer);
    const reveal = () => {
      setCurrent(selected());
      if (location.hash) document.getElementById(location.hash.slice(1))?.scrollIntoView();
    };
    reveal();
    window.addEventListener('hashchange', reveal);
    return () => window.removeEventListener('hashchange', reveal);
  }, []);
  return <DesignLayout section="docs" title="Vis Docs" logo={import.meta.env.DEV ? '/vis-logo.png' : 'vis-cut-48.png'} initial={initial}
    navigation="Docs navigation" sections="Manual sections" search="Find a guide" entries={entries}
    current={current} main={main} searchControl={<div className="manual-content manual-search"
      ref={node => { if (node) node.append(search); }} />}>
    <div className="manual-content flex items-start gap-(--layout-xl) py-(--layout-xxl)">
      <div className="min-w-0 flex-1" ref={content} />
      {examples.map((block, index) => createPortal(
        <div data-code-copy className="absolute right-(--layout-lg) flex h-[1lh] items-center">
          <Button className="[&_svg]:size-(--icon-action)" copy={block.querySelector('code')!.textContent} label="Copy code" />
        </div>, block, String(index),
      ))}
      <div className="sticky top-(--layout-lg) hidden w-52 shrink-0 empty:hidden xl:block" ref={side} />
    </div>
  </DesignLayout>;
}

let saved: string | null = null;
try { saved = sessionStorage.getItem('vis.reference.theme'); } catch { /* Storage is optional. */ }
const theme = normalizeThemePref(new URLSearchParams(location.search).get('theme') ?? saved);
paintThemePref(theme);
followSystemTheme();
const root = document.createElement('div');
root.id = 'root';
const style = document.querySelector<HTMLLinkElement>('link[data-reference-style]');
if (style) style.media = 'all';
document.body.replaceChildren(root);
document.querySelector<HTMLLinkElement>('link[href="assets/theme.css"]')!.disabled = true;
createRoot(root).render(<Manual initial={theme} />);
