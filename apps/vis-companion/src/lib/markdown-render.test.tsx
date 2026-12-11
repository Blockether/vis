import { readdirSync, readFileSync } from 'node:fs';
import { renderToStaticMarkup } from 'react-dom/server';
import ReactMarkdown, { type Components } from 'react-markdown';
import remarkBreaks from 'remark-breaks';
import remarkGfm from 'remark-gfm';
import { describe, expect, it, vi } from 'vitest';
import type { MarkdownSettings } from './markdown-render';

/** Every case starts with an empty cache. */
async function fresh() {
  vi.resetModules();
  return import('./markdown-render');
}

const gfm = [[remarkGfm, { singleTilde: false }]] as NonNullable<MarkdownSettings['remarkPlugins']>;

/** The settings that the transcript renders with: message, reasoning and the inline variants. */
const VARIANTS: Record<string, MarkdownSettings> = {
  message: {
    remarkPlugins: gfm,
    rehypePlugins: [() => (tree) => void tree],
    urlTransform: (url) => (url.startsWith('file:') ? url : url.toUpperCase()),
  },
  breaks: { remarkPlugins: [...gfm, remarkBreaks] },
  inline: { remarkPlugins: gfm, allowedElements: ['p', 'strong', 'em', 'del', 'code'], unwrapDisallowed: true },
  inlineLinks: {
    remarkPlugins: gfm,
    allowedElements: ['p', 'strong', 'em', 'del', 'code', 'a'],
    skipHtml: true,
    unwrapDisallowed: true,
  },
};

/** Texts with each construct the transcript shows, and the first two sections of each manual page. */
function corpus(): string[] {
  const texts = [
    '# Title\n\nA *line* with **marks**, `code`, ~~old~~ and ~/home.\nNext line.',
    '- [x] done\n- [ ] open\n  1. nested\n  2. list\n\n> quote\n> more',
    '| a | b |\n| :- | -: |\n| 1 | `x` |\n\n---\n\n![plot](plots/a%20b.png)\n\nText ![s](https://e.com/s.png) end.',
    '<b>raw</b> and <script>alert(1)</script>\n\n<div>\nblock html\n</div>',
    '[x](javascript:alert(1)) [y](file:///tmp/a.txt#L3) <https://e.com> https://bare.example/path.',
    'Footnote[^1].\n\n[^1]: The note.\n\n[ref][g]\n\n[g]: https://e.com/g',
    '```ts\nconst a = 1;\n```\n\n    indented\n\n```diff\n-a\n+b\n```',
    '',
    'line one\nline two  \nline three\\\nfour',
  ];
  const docs = new URL('../../../../resources/vis-docs/', import.meta.url);
  for (const name of readdirSync(docs).sort()) {
    if (!name.endsWith('.md')) continue;
    texts.push(...readFileSync(new URL(name, docs), 'utf8').split(/\n(?=## )/).slice(0, 2));
  }
  return texts;
}

/** Components that show the node each one gets, so a changed tree changes the markup. */
const components: Components = {
  a: ({ children, href, node }) => (
    <a href={href} data-tag={node?.tagName} data-bare={String(node?.properties?.dataBare ?? '')}>
      {children}
    </a>
  ),
  p: ({ children }) => <p className="p">{children}</p>,
};

describe('markdownRenderer', () => {
  it('renders what react-markdown renders with the same settings', async () => {
    const { markdownRenderer } = await fresh();
    const texts = corpus();
    expect(texts.length).toBeGreaterThan(50);
    for (const [name, settings] of Object.entries(VARIANTS)) {
      const render = markdownRenderer(settings);
      for (const text of texts) {
        const expected = renderToStaticMarkup(
          <ReactMarkdown {...settings} components={components}>
            {text}
          </ReactMarkdown>,
        );
        // The first render builds the tree; the second takes the kept one.
        expect(renderToStaticMarkup(render(text, components)), `${name}: ${text.slice(0, 60)}`).toBe(expected);
        expect(renderToStaticMarkup(render(text, components)), `${name} kept: ${text.slice(0, 60)}`).toBe(expected);
      }
    }
  }, 60_000);

  it('parses a text once and renders it with the components of each render', async () => {
    const { markdownRenderer } = await fresh();
    let parses = 0;
    const countParses = function countParses(this: { parser?: (doc: string, file: unknown) => unknown }) {
      const parse = this.parser;
      if (!parse) return;
      this.parser = (doc, file) => {
        parses += 1;
        return parse(doc, file);
      };
    };
    const render = markdownRenderer({ remarkPlugins: [...gfm, countParses] as MarkdownSettings['remarkPlugins'] });
    const text = 'Read **the plan**.';
    expect(renderToStaticMarkup(render(text, {}))).toBe('<p>Read <strong>the plan</strong>.</p>');
    expect(renderToStaticMarkup(render(text, { strong: ({ children }) => <b>{children}</b> }))).toBe(
      '<p>Read <b>the plan</b>.</p>',
    );
    expect(parses).toBe(1);
  });

  it('keeps the trees of two renderers of one text apart', async () => {
    const { markdownRenderer } = await fresh();
    const text = 'one\ntwo';
    const plain = markdownRenderer({ remarkPlugins: gfm });
    const broken = markdownRenderer({ remarkPlugins: [...gfm, remarkBreaks] });
    expect(renderToStaticMarkup(plain(text, {}))).toBe('<p>one\ntwo</p>');
    expect(renderToStaticMarkup(broken(text, {}))).toBe('<p>one<br/>\ntwo</p>');
    expect(renderToStaticMarkup(plain(text, {}))).toBe('<p>one\ntwo</p>');
  });
});
