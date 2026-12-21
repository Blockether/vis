import type { Root } from 'mdast';
import { visit } from 'unist-util-visit';
import 'katex/dist/katex.min.css';
import './markdown-math.css';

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
