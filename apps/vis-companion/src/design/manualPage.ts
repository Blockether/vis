import { createElement } from 'react';
import { listProps, markerColumn } from '@/components/Markdown/list';
import type { Entry, ReferencePage } from './DesignLayout';
import { Manual } from './Manual';
import { highlightSegments } from '@/lib/syntax';
import { manualHref } from './reference';

function articleStyles() {
  if (document.querySelector('link[href*="assets/article.css"]')) return;
  const style = document.createElement('link');
  style.rel = 'stylesheet';
  style.href = manualHref('assets/article.css');
  return new Promise<void>((resolve, reject) => {
    style.onload = () => resolve();
    style.onerror = () => { style.remove(); reject(Error('Missing article styles')); };
    document.head.prepend(style);
  });
}

function examplesOf(article: HTMLElement) {
  return Array.from(article.querySelectorAll<HTMLElement>('pre > code'), code => {
    const pre = code.parentElement!;
    const block = document.createElement('div');
    block.className = 'code-example';
    pre.replaceWith(block);
    block.append(pre);
    const language = /language-([\w-]+)/.exec(code.className)?.[1] ?? '';
    code.replaceChildren(...highlightSegments(code.textContent, language).map(segment => {
      const span = document.createElement('span');
      span.className = segment.className;
      span.textContent = segment.text;
      return span;
    }));
    return block;
  });
}

export async function manualPage(url: URL, first: boolean): Promise<ReferencePage> {
  const request = new URL(url);
  if (import.meta.env.DEV) request.searchParams.set('article', '');
  const source = first ? document : await fetch(request).then(async response => {
    if (!response.ok) throw Error('Manual unavailable');
    // Keep images inert until the router has switched from the SDK or design URL.
    const template = document.createElement('template');
    template.innerHTML = await response.text();
    return template.content;
  });
  const article = source.querySelector<HTMLElement>('article.content');
  if (!article) throw Error('Missing manual article');
  await articleStyles();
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
  for (const node of source.querySelectorAll<HTMLElement>('.nav .nav-sec, .nav .nav-grp > summary, .nav a')) {
    const label = node.textContent.trim();
    const href = node.getAttribute('href');
    if (href) entries.push({ href, id: href, label, group, keywords: label.toLowerCase() });
    else group = label;
  }
  const file = url.pathname.split('/').pop() || 'index.html';
  const current = entries.find(entry => entry.id === file + url.hash)?.id
    ?? entries.find(entry => entry.id.split('#')[0] === file)?.id ?? '';
  return {
    section: 'docs', path: url.pathname, title: source.querySelector('title')?.textContent, navigation: 'Docs navigation',
    sections: 'Manual sections', entries, current,
    children: createElement(Manual, {
      key: url.pathname, article, examples: examplesOf(article),
      toc: source.querySelector<HTMLElement>('aside.toc'), footer: source.querySelector<HTMLElement>('.foot'),
    }),
  };
}
