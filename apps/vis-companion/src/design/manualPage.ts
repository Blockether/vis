import { manualDocument } from './manualDocument';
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

export async function manualPage(url: URL, first: boolean) {
  const source = first ? document : await fetch(url).then(async response => {
    if (!response.ok) throw Error('Manual unavailable');
    // Keep images inert until the router has switched from the SDK or design URL.
    const template = document.createElement('template');
    template.innerHTML = await response.text();
    return template.content;
  });
  const manual = source.querySelector('.manual-content');
  if (!manual?.querySelector('article.content')) throw Error('Missing manual article');
  await articleStyles();
  return manualDocument(source, url.pathname, {
    content: manual.firstElementChild!.innerHTML, side: manual.lastElementChild!.innerHTML,
  }, first ? '' : url.hash);
}
