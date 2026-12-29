import { randomUuid } from './uuid';
import type { Element as HastElement, ElementContent, Properties, Root } from 'hast';

// Parse only document HTML in an inert template. Rebuild a small set of elements.
// Never mount the template or copy arbitrary attributes, styles or event handlers.
const allowed = new Set([
  'a', 'abbr', 'b', 'blockquote', 'br', 'code', 'dd', 'del', 'details', 'div', 'dl', 'dt',
  'em', 'figcaption', 'figure', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'hr', 'i', 'img',
  'ins', 'kbd', 'li', 'mark', 'ol', 'p', 'picture', 'pre', 's', 'samp', 'small', 'span',
  'strong', 'sub', 'summary', 'sup', 'table', 'tbody', 'td', 'tfoot', 'th', 'thead', 'tr', 'u', 'ul',
]);

function imageRow(element: Element) {
  const links = Array.from(element.children);
  return links.length > 1 && !element.textContent.trim() && links.every(link =>
    link.localName === 'a' && link.childElementCount === 1 && link.firstElementChild?.localName === 'img'
  );
}

function properties(element: Element, dark: boolean): Properties {
  const props: Properties = {};
  const align = element.getAttribute('align');
  if (align && ['left', 'center', 'right'].includes(align)) props.align = align;
  if (element.hasAttribute('title')) props.title = element.getAttribute('title') ?? undefined;
  if (element.localName === 'p') props.dataDocumentParagraph = true;
  if ((element.localName === 'p' || element.localName === 'h2') && imageRow(element)) {
    props.dataImageRow = element.closest('[align]')?.getAttribute('align') ?? 'left';
  }
  if (element.localName === 'a') props.href = element.getAttribute('href') ?? undefined;
  if (element.localName === 'details') props.open = element.hasAttribute('open');
  if (element.localName === 'img') {
    props.alt = element.getAttribute('alt') ?? '';
    props.src = element.getAttribute('src') ?? '';
    props.dataDocumentImage = true;
    if (element.parentElement?.localName === 'picture') {
      for (const source of element.parentElement.querySelectorAll(':scope > source')) {
        const media = source.getAttribute('media')?.replace(/\s/g, '');
        if (media !== (dark ? '(prefers-color-scheme:dark)' : '(prefers-color-scheme:light)')) continue;
        const src = source.getAttribute('srcset')?.trim().split(/[\s,]/)[0];
        if (src) props.src = src;
        break;
      }
    }
    for (const key of ['width', 'height']) {
      const value = element.getAttribute(key);
      if (value && /^\d{1,4}%?$/.test(value)) props[key] = value;
    }
  }
  return props;
}

export function documentHtml(dark: boolean) {
  return () => (tree: Root) => {
    if (typeof document === 'undefined') return;
    function expand(parent: Root | HastElement) {
      for (const child of parent.children) if (child.type === 'element') expand(child);
      if (!parent.children.some(child => child.type === 'raw')) return;
      // Keep Markdown between inline tags as its original nodes, including code and math.
      const saved = new Map<string, ElementContent>();
      const prefix = randomUuid();
      const template = document.createElement('template');
      template.innerHTML = parent.children.map(child => {
        if (child.type === 'raw') return child.value;
        if (child.type === 'doctype') return '';
        const key = prefix + saved.size;
        saved.set(key, child);
        return '<!--' + key + '-->';
      }).join('');
      function convert(node: Node, depth: number): ElementContent[] {
        if (depth > 64) return [];
        if (node.nodeType === Node.TEXT_NODE) return [{ type: 'text', value: node.textContent ?? '' }];
        if (node.nodeType === Node.COMMENT_NODE) {
          const original = saved.get(node.nodeValue ?? '');
          return original ? [original] : [];
        }
        if (node.nodeType !== Node.ELEMENT_NODE) return [];
        const element = node as Element;
        const tagName = element.localName;
        if (!allowed.has(tagName)) return [];
        const href = element.getAttribute('href');
        if (tagName === 'a' && href?.endsWith(dark ? '#gh-light-mode-only' : '#gh-dark-mode-only')) return [];
        const children = Array.from(node.childNodes).flatMap(child => convert(child, depth + 1));
        return [{ type: 'element', tagName, properties: properties(element, dark), children }];
      }
      parent.children = Array.from(template.content.childNodes).flatMap(child => convert(child, 0));
    }
    expand(tree);
  };
}
