import { createElement } from 'react';
import { renderToString } from 'react-dom/server';
import { listProps } from '@/components/Markdown/list';
import { highlightSegments } from '@/lib/syntax';
import { AUTO_THEME_PREF } from '@/lib/themes.generated';
import { DesignLayout } from './DesignLayout';
import { manualDocument } from './manualDocument';

/** Replace the standalone manual with the real portal before the browser receives any HTML. */
export function prerender(document: Document, file: string, logo: string) {
  const article = document.querySelector<HTMLElement>('article.content');
  if (!article) throw Error('Missing manual article in ' + file);
  const { role, className } = listProps();
  for (const list of article.querySelectorAll('ul, ol')) {
    list.setAttribute('role', role);
    list.classList.add(...className.split(' '));
  }
  for (const code of article.querySelectorAll<HTMLElement>('pre > code')) {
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
  }
  const footer = article.querySelector('.foot');
  footer?.remove();
  const toc = document.querySelector('aside.toc');
  const page = manualDocument(document, file, {
    content: article.outerHTML + (footer?.outerHTML ?? ''),
    side: toc && toc.children.length > 1 ? toc.outerHTML : '',
  });
  page.logo = logo;
  const root = document.createElement('div');
  root.id = 'root';
  root.dataset.prerendered = '';
  root.innerHTML = renderToString(createElement(DesignLayout, { page, initial: AUTO_THEME_PREF }));
  for (const preload of root.querySelectorAll(':scope > link[rel="preload"]')) document.head.append(preload);
  document.querySelector('link[href="assets/theme.css"]')?.remove();
  document.body.replaceChildren(root);
}
