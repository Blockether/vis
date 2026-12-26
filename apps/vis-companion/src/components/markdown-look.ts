import type { MarkdownBlock, MarkdownMark } from '../lib/markdown-source';

/**
 * THE LOOK OF MARKDOWN, for the text that `Markdown` renders and for the message box, which
 * shows the same look while somebody types.
 */

/** The size of each heading in a message. A tool result has smaller ones of its own. */
export const HEADING_TYPE = {
  heading1: 'type-markdown-title',
  heading2: 'type-heading',
  heading3: 'type-section',
  heading4: 'type-group',
  heading5: 'type-description-compact',
  heading6: 'type-description-compact',
} as const;

/** Weight, ink and case of each mark, at any size. */
export const MARKDOWN_LOOK = {
  strong: 'emphasis-heading',
  em: 'slant-aside',
  del: 'line-through',
  // Inline code flows with the line. A value longer than the column continues on the next
  // line, and the tint follows each fragment, so no box grows to the full column width.
  // Move a short identifier to the next line before breaking inside it.
  // It never gets a hyphen that the author did not write.
  code: 'mx-(--layout-pixel) box-decoration-clone hyphens-manual rounded-none bg-result-path px-(--layout-hairline) py-(--layout-pixel) face-app emphasis-label text-result-path-foreground wrap-break-word',
  link: 'emphasis-label text-link',
  heading1: 'spacing-headline emphasis-heading text-heading-1',
  heading2: 'spacing-heading emphasis-heading text-heading-2',
  heading3: 'emphasis-heading text-heading-3',
  heading4: 'emphasis-heading text-heading-3',
  heading5: 'emphasis-heading text-heading-3',
  heading6: 'casing-heading spacing-group emphasis-heading text-heading-3',
} as const satisfies Record<MarkdownMark, string>;

/** The frame, ink and indent of each block. */
export const BLOCK_LOOK = {
  item: 'my-(--layout-hairline)',
  quote: 'border-l border-edge-strong text-dialog-hint',
  code: 'border border-edge-strong bg-code',
  table: 'text-left face-app hyphens-none',
} as const satisfies Record<MarkdownBlock['kind'], string>;

/** The text of a code block, inside its frame. */
export const CODE_TEXT = 'text-left face-app type-trace-detail text-code-foreground';

/** The classes of a run of words in the message box. */
export function runLook(marks: readonly MarkdownMark[]): string {
  return marks.map((mark) => [HEADING_TYPE[mark as keyof typeof HEADING_TYPE], MARKDOWN_LOOK[mark]].filter(Boolean).join(' ')).join(' ');
}

/** The classes of a block in the message box. Its `data-marker` draws a list marker, as in `index.css`. */
export function blockLook(kind: MarkdownBlock['kind']): string {
  const inner = {
    item: '',
    quote: 'my-(--layout-xs) pl-(--layout-lg)',
    code: `my-(--layout-xs) px-(--layout-md) py-(--layout-control) hyphens-none face-code [overflow-wrap:anywhere] ${CODE_TEXT}`,
    table: '',
  }[kind];
  return `block ${BLOCK_LOOK[kind]} ${inner}`.trim();
}
