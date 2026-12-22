import type { KatexOptions } from 'katex';
import type { Root } from 'mdast';
import { visit } from 'unist-util-visit';
import 'katex/dist/katex.min.css';
import './markdown-math.css';

export const mathOptions: KatexOptions = {
  maxExpand: 500,
  maxSize: 20,
  // KaTeX writes global definitions into this object. Start fresh for each formula.
  get macros() {
    return { '\\textsc': '\\htmlClass{math-small-caps}{\\text{#1}}' };
  },
  // Allow only the fixed class used by the small caps macro.
  trust: (context) => context.command === '\\htmlClass' && context.class === 'math-small-caps',
  strict: (code) => code === 'htmlExtension' ? 'ignore' : 'warn',
};

/** A single-line $$…$$ is inline math to remark. Keep the author's display intent. */
export function remarkMathDelimiters() {
  return (tree: Root, file: { value: unknown }) => {
    const source = String(file.value);
    visit(tree, 'inlineMath', (node, index, parent) => {
      if (!node.position || !parent || index === undefined) return;
      const start = node.position.start.offset;
      const end = node.position.end.offset;
      if (start === undefined || end === undefined) return;
      if (source.startsWith('$$', start)) {
        if (node.data) node.data.hProperties = { className: ['language-math', 'math-display'] };
      } else if (/^\d/.test(node.value) && /\d/.test(source.charAt(end))) {
        // The dollar signs in "$5 or $10" both open prices.
        parent.children[index] = { type: 'text', value: source.slice(start, end), position: node.position };
      }
    });
  };
}

// A single answer can cover many screens. Skip offscreen equations only once
// their actual content height is known. KaTeX display lines scroll, never wrap.
export function measureEquation(block: HTMLElement | null) {
  if (!block || typeof ResizeObserver === 'undefined') return;
  const observer = new ResizeObserver(([entry]) => {
    const height = entry?.contentRect.height;
    if (!height) return;
    block.style.containIntrinsicHeight = `auto ${height}px`;
    block.style.contentVisibility = 'auto';
  });
  observer.observe(block);
  return () => {
    observer.unobserve(block);
    block.style.contentVisibility = '';
    block.style.containIntrinsicHeight = '';
  };
}
