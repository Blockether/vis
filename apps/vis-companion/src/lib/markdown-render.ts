import type { Nodes, Parents, Root } from 'hast';
import { toJsxRuntime } from 'hast-util-to-jsx-runtime';
import { urlAttributes } from 'html-url-attributes';
import type { ReactElement } from 'react';
import { Fragment, jsx, jsxs } from 'react/jsx-runtime';
import { defaultUrlTransform, type Components, type Options } from 'react-markdown';
import rehypeKatex from 'rehype-katex';
import remarkMath, { type Options as MathOptions } from 'remark-math';
import { mathOptions, measureEquation, remarkMathDelimiters } from './markdown-math';
import remarkParse from 'remark-parse';
import remarkRehype from 'remark-rehype';
import { unified } from 'unified';
import { visit } from 'unist-util-visit';
import { blockOffsets, cachedTree, noteStarts } from './markdown-trees';

/**
 * How a renderer turns markdown into elements: the same settings as `react-markdown`.
 * A setting holds for every text of the renderer, so the settings are fixed when it is made.
 */
export type MarkdownSettings = Pick<
  Options,
  'remarkPlugins' | 'rehypePlugins' | 'urlTransform' | 'allowedElements' | 'skipHtml' | 'unwrapDisallowed'
> & { math?: MathOptions };

/** Renders one markdown text with the components of this render. */
export type MarkdownRenderer = (text: string, components: Components) => ReactElement;

/** A kept render of one text: the finished HTML tree and where its top-level blocks start. */
interface Rendered {
  tree: Root;
  starts: readonly number[] | undefined;
}

let made = 0;

/**
 * A renderer that gives what `<ReactMarkdown {...settings}>` gives, with less work.
 *
 * `react-markdown` builds a new unified processor for every element it renders, parses the
 * text, turns the syntax tree into an HTML tree and then into React elements. Only the last
 * step depends on the components, which change with each render. This renderer builds its
 * processor once, and keeps the HTML tree of each text (see `cachedTree`). A text rendered
 * again only builds its elements. The kept tree is shared, so components only read `node`.
 */
export function markdownRenderer(settings: MarkdownSettings): MarkdownRenderer {
  // Label renderers strip spans and MathML. Leave their source intact.
  const math = !settings.allowedElements;
  const processor = unified()
    .use(remarkParse)
    .use(math ? [[remarkMath, settings.math ?? {}], remarkMathDelimiters] : [])
    .use(settings.remarkPlugins ?? [])
    .use(remarkRehype, { allowDangerousHtml: true })
    .use(settings.rehypePlugins ?? [])
    .use(math ? [[rehypeKatex, mathOptions]] : [])
    .freeze();
  made += 1;
  const prefix = `${made}\u0000`;
  const build = (text: string): Rendered => {
    const syntax = processor.parse(text);
    const tree = processor.runSync(syntax, text);
    finish(tree, settings);
    return { tree, starts: blockOffsets(syntax) };
  };
  return (text, components) => {
    const rendered = cachedTree(prefix + text, text, () => build(text));
    noteStarts(text, rendered.starts);
    return toJsxRuntime(rendered.tree, {
      Fragment,
      components,
      ignoreInvalidStyle: true,
      jsx,
      jsxs,
      passKeys: true,
      passNode: true,
    } as Parameters<typeof toJsxRuntime>[1]) as ReactElement;
  };
}

/** What `react-markdown` does to the HTML tree before it builds elements: raw HTML, URLs, the element list. */
function finish(tree: Root, settings: MarkdownSettings): void {
  const { allowedElements, skipHtml, unwrapDisallowed } = settings;
  const urlTransform = settings.urlTransform ?? defaultUrlTransform;
  visit(tree, (node: Nodes, index: number | undefined, parent: Parents | undefined) => {
    if (node.type === 'raw' && parent && typeof index === 'number') {
      if (skipHtml) parent.children.splice(index, 1);
      else parent.children[index] = { type: 'text', value: node.value };
      return index;
    }
    if (node.type !== 'element') return undefined;
    const classes = node.properties.className;
    if (node.tagName === 'span' && Array.isArray(classes) && classes.includes('katex-display')) {
      // The JSX runtime forwards this ref. A new tree resets the old measurement.
      Object.assign(node.properties, { ref: (block: HTMLElement | null) => measureEquation(block) });
    }
    for (const key in urlAttributes) {
      if (Object.hasOwn(urlAttributes, key) && Object.hasOwn(node.properties, key)) {
        const test = urlAttributes[key];
        if (test === null || test.includes(node.tagName)) {
          node.properties[key] = urlTransform(String(node.properties[key] || ''), key, node);
        }
      }
    }
    if (allowedElements && !allowedElements.includes(node.tagName) && parent && typeof index === 'number') {
      if (unwrapDisallowed && node.children) parent.children.splice(index, 1, ...node.children);
      else parent.children.splice(index, 1);
      return index;
    }
    return undefined;
  });
}
