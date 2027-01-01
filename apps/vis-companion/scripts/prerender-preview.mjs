import { JSDOM } from 'jsdom';
import { prerender } from '../src/design/prerender.ts';

export function renderPreview(html, name) {
  const dom = new JSDOM(html);
  try {
    prerender(dom.window.document, name, '/vis-logo.png');
    return dom.serialize();
  } finally {
    dom.window.close();
  }
}
