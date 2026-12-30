import { documentHtml } from '@/lib/document-html';
import type { GatewayClient } from '@/lib/gateway';
import { useSessionFile } from '@/lib/session-file';
import {
  Children,
  createContext,
  Fragment,
  isValidElement,
  memo,
  useContext,
  useState,
  type CSSProperties,
  type ReactNode,
} from 'react';
import { defaultUrlTransform } from 'react-markdown';
import remarkBreaks from 'remark-breaks';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { PROSE } from '@/components/Text/Text';
import { cn } from '@/lib/utils';
import { ArtifactLinkContext } from '@/lib/artifact-links';
import { fileLinkLabel, fileLocation } from '@/lib/file-links';
import { stripMarks } from '@/lib/highlight-marks';
import { keyed } from '@/lib/keyed';
import { markdownRenderer } from '@/lib/markdown-render';
import { advanceSplit, blockStartsOf, remarkMessageGfm, wholeSplit, type SplitPiece } from '@/lib/markdown-trees';
import { linkedSessionId, remarkBareLinks } from '@/lib/message-links';
import { useOpenPath } from '@/lib/open-path';
import { ProseLanguage, textLanguage } from '@/lib/text-language';
import { fileOfHref, fileOfName, TurnFilesContext } from '@/lib/turn-files';
import { repeatsUrl } from '@/lib/web-links';
import { DiffBlock } from '@/components/DiffBlock/DiffBlock';
import { SyntaxCodeBlock } from '@/components/SyntaxCodeBlock/SyntaxCodeBlock';
import { DataTable } from '@/components/DataTable/DataTable';
import { CheckIcon } from '@/components/Icons/Icons';
import { JustifiedProse } from '@/components/JustifiedProse/JustifiedProse';
import { FileUrlLink, SessionLink, TEXT_LINK as MARKDOWN_LINK, WebLink } from '@/components/LinkedText/LinkedText';
import { AUTHORED_MATH, authoredMarkdown, isLiteralLine, remarkAuthored, remarkChips } from '@/lib/markdown-source';
import { BLOCK_LOOK, HEADING_TYPE, MARKDOWN_LOOK } from '@/lib/ui/markdown-look';
import { mediaMeta } from '@/lib/media-info';
import { MermaidBlock } from '@/components/MermaidBlock/MermaidBlock';

export type OpenAttachment = (attachmentId: string) => void;

const ATTACHMENT_HREF =
  /^attachment:(?:\/\/)?([0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12})$/i;
function attachmentIdFromHref(href: string): string | null {
  return ATTACHMENT_HREF.exec(href)?.[1] ?? null;
}

/** The text of a Markdown node without its marks. */
function hastText(node: HastNode | undefined): string {
  if (!node) return '';
  return node.type === 'text' ? (node.value ?? '') : (node.children ?? []).map(hastText).join('');
}

/**
 * Keep a canonical attachment id and a `file:///` URL beyond react-markdown's safe URL
 * schemes. A file URL never becomes a real link: the `a` renderer opens it in the file
 * preview of the app (#449).
 */
function markdownUrlTransform(url: string): string {
  return attachmentIdFromHref(url) || fileLocation(url) ? url : defaultUrlTransform(url);
}

/** Messages parse as GitHub markdown. */
const MARKDOWN_PLUGINS = [remarkMessageGfm, remarkBareLinks];
const HARD_BREAK_PLUGINS = [remarkMessageGfm, remarkBareLinks, remarkBreaks];

type HastNode = {
  type: string;
  tagName?: string;
  value?: string;
  properties?: object;
  children?: HastNode[];
};

/**
 * Marks an image that is the only content of its paragraph or list item. Such an image is a
 * figure; an image between words is an inline picture, such as an item sprite in a list.
 */
function rehypeStandaloneImages() {
  const visit = (node: HastNode) => {
    const content = (node.children ?? []).filter(
      (child) => !(child.type === 'text' && !child.value?.trim()) && child.tagName !== 'br',
    );
    if (
      (node.tagName === 'p' || node.tagName === 'li') &&
      content.length > 0 &&
      content.every((child) => child.tagName === 'img')
    )
      for (const image of content) image.properties = { ...image.properties, dataStandalone: true };
    node.children?.forEach(visit);
  };
  return visit;
}

const IMAGE_PLUGINS = [rehypeStandaloneImages];

/** A message that a person wrote: the same look, with the grammar of `markdown-source`. */
const AUTHORED_MARKDOWN = markdownRenderer({
  remarkPlugins: [remarkMessageGfm, remarkAuthored, remarkChips, remarkBareLinks, remarkBreaks],
  rehypePlugins: IMAGE_PLUGINS,
  urlTransform: markdownUrlTransform,
  math: AUTHORED_MATH,
});

function documentRenderer(dark: boolean) {
  return markdownRenderer({
    remarkPlugins: MARKDOWN_PLUGINS,
    rehypePlugins: [documentHtml(dark), ...IMAGE_PLUGINS],
    urlTransform: markdownUrlTransform,
  });
}
const DOCUMENT_MARKDOWN = { dark: documentRenderer(true), light: documentRenderer(false) };

export type DocumentSource = { client: GatewayClient; sid: string; path: string };

function imagePath(path: string, url: string) {
  try {
    const name = decodeURIComponent(url.split(/[?#]/)[0]).replace(/^\.\//, '');
    if (!isLocalHref(name) || /[\\:\0]/.test(name) || name.split('/').includes('..')) return;
    if (/\.(png|jpe?g|gif|webp|svg|avif|bmp|ico)$/i.test(name)) return path.slice(0, path.lastIndexOf('/') + 1) + name;
  } catch {
    return;
  }
}

function imageRowClass(align: unknown) {
  return cn(
    'flex flex-wrap items-center [&>a]:min-w-0 [&>a]:max-w-full [&>a>img]:block',
    align === 'center' && 'justify-center',
    align === 'right' && 'justify-end',
  );
}

type DocumentPictureProps = {
  alt: string;
  title?: string;
  width?: string | number;
  height?: string | number;
};

function DocumentPicture({ src, alt, height, ...props }: DocumentPictureProps & { src: string }) {
  // Preflight sets height: auto, which overrides the HTML height attribute.
  const size = typeof height === 'string' && height.endsWith('%') ? height : Number(height);
  return (
    <img
      {...props}
      src={src}
      alt={alt}
      referrerPolicy="no-referrer"
      style={height == null ? undefined : { height: size }}
      className="inline-block max-w-full object-contain align-middle"
    />
  );
}

function DocumentImage({ client, sid, path, ...props }: DocumentSource & DocumentPictureProps) {
  const { picture } = useSessionFile(client, sid, path);
  return picture ? <DocumentPicture {...props} src={picture} /> : <span>{props.alt}</span>;
}

/** A message: GitHub markdown, with figures and the links that this app opens. */
const MESSAGE_MARKDOWN = markdownRenderer({
  remarkPlugins: MARKDOWN_PLUGINS,
  rehypePlugins: IMAGE_PLUGINS,
  urlTransform: markdownUrlTransform,
});
/**
 * A newline the model authored is a HARD break in reasoning: the engine's
 * `reasoning->ast` emits `[:br]` for it and the TUI paints it as its own row.
 * CommonMark would otherwise flow those lines into one paragraph.
 */
const HARD_BREAK_MARKDOWN = markdownRenderer({
  remarkPlugins: HARD_BREAK_PLUGINS,
  rehypePlugins: IMAGE_PLUGINS,
  urlTransform: markdownUrlTransform,
});
/** Marks within one line (see `InlineMarkdown`); other elements unwrap to their text. */
const INLINE_MARKDOWN = markdownRenderer({
  remarkPlugins: MARKDOWN_PLUGINS,
  allowedElements: ['p', 'strong', 'em', 'del', 'code'],
  unwrapDisallowed: true,
});
/** Marks within one line with HTTP(S) links; raw HTML drops. */
const INLINE_LINK_MARKDOWN = markdownRenderer({
  remarkPlugins: MARKDOWN_PLUGINS,
  allowedElements: ['p', 'strong', 'em', 'del', 'code', 'a'],
  skipHtml: true,
  unwrapDisallowed: true,
});
/** A figure keeps its proportions inside the column and at most a phone screen of height. */
const FIGURE_IMAGE_CLASS = 'my-(--layout-sm) block h-auto max-h-80 w-auto max-w-full object-contain';
/** A picture in running text, such as an item sprite, keeps the line height of its text. */
const INLINE_IMAGE_CLASS =
  'inline-block h-auto max-h-[1lh] w-auto max-w-full object-contain align-top';

/** Inline code. The name of a file of the turn is a link to that file. */
function InlineCode({ whole, children }: { whole: string; children: ReactNode }) {
  const turn = useContext(TurnFilesContext);
  const file = turn && fileOfName(turn.files, whole.trim());
  if (!file) return <code className={MARKDOWN_LOOK.code}>{children}</code>;
  const shown = extractText(children);
  return turn.link(file, shown, whole.startsWith(shown));
}

/** Relative links are local names, not routes in the Companion web application. */
function isLocalHref(href: string): boolean {
  return !/^(?:[a-z][a-z0-9+.-]*:|\/|#|\?)/i.test(href);
}

/** The filename at the end of a local image path, such as `/tmp/plot.png` or `plots/a%20b.png`. */
function localFilename(path: string): string {
  const base = path.split(/[?#]/)[0].split(/[\\/]/).pop() ?? '';
  try {
    return decodeURIComponent(base);
  } catch {
    return base;
  }
}

/** The picture a `vis-image` fence names: summary, host path, mime, `WxH` and size, one per line. */
function imageFence(body: string): { name: string; path: string; meta: string } {
  const [summary = '', path = '', mime = '', dims = '', size = ''] = body
    .split('\n')
    .map((line) => line.trim());
  const name =
    /^\[Image: (.+?)(?: \d+[×x]\d+)?(?:,[^\]]*)?\]$/.exec(summary)?.[1] ||
    localFilename(path);
  const meta = [mediaMeta({ filename: name, media_type: mime }), dims, size].filter(Boolean);
  return { name, path, meta: meta.join(' · ') };
}

// Shared files cannot resolve links against the reader's session or fetch remote images.
const InlinePreview = createContext(false);

/** How a markdown text renders. All pieces of one text render with the same options. */
type MarkdownOptions = {
  documentMode?: 'dark' | 'light';
  source?: DocumentSource;
  streaming?: boolean;
  compact?: boolean;
  hardBreaks?: boolean;
  /** Compose authored reasoning lines separately while retaining their hard breaks. */
  justifyHardBreaks?: boolean;
  /** A person wrote the text: each new line is a new line, and nothing that they typed vanishes. */
  authored?: boolean;
  /** The chips of an authored text, in the order of `joinChips`. */
  chips?: readonly ReactNode[];
  /** The enclosing result owns the frame and padding of nested code and diffs. */
  nested?: boolean;
  onOpenAttachment?: OpenAttachment;
  /** Embedded result dividers share the level below their enclosing step. */
  headingLevel?: 1 | 2 | 3 | 4 | 5 | 6;
};

/** An authored line that keeps its own spacing. */
const LITERAL_LINE = 'whitespace-pre-wrap text-left';

/** A line with the indent that `authoredMarkdown` kept, as the plain spaces of its author. */
function asTyped(line: ReactNode[]): ReactNode[] {
  const first = line.findIndex((part) => part !== '');
  return line.map((part, index) =>
    (index === first && typeof part === 'string' ? part.replace(/^\u00a0+/, (indent) => ' '.repeat(indent.length)) : part));
}

/** One piece of a markdown text: whole top-level blocks, without the frame of the text. */
const MarkdownPiece = memo(function MarkdownPiece({
  children,
  streaming,
  documentMode,
  source: fileSource,
  compact = false,
  hardBreaks = false,
  justifyHardBreaks = false,
  authored = false,
  chips,
  nested = false,
  onOpenAttachment,
  headingLevel,
}: MarkdownOptions & { children: string }) {
  // Tool and activity prose stays on the same compact scale as its tables and code.
  // Only transcript messages use the full-size reading column.
  const artifactLinks = useContext(ArtifactLinkContext);
  const turn = useContext(TurnFilesContext);
  const openPath = useOpenPath();
  const inlinePreview = useContext(InlinePreview);
  const runningText = nested ? 'type-trace-caption text-left' : PROSE;
  // A heading inside a tool result card is a STRUCTURAL divider — one file in a
  // multi-file `cat`, one occurrence in an index, one step in a batch — not a
  // document hierarchy. The card body is `text-meta` (10px), so `### path · L12-30`
  // rendered at `text-body`/`text-title` towered over the very rows it labels. Nested
  // headings therefore step DOWN to the card's own scale and separate by weight,
  // case and rule instead of by size.
  const heading = (nestedClass: string, compactClass: string, fullClass: string) =>
    `markdown-heading ${nested ? nestedClass : compact ? compactClass : fullClass}`;
  // An artifact named in prose opens in the reader instead of navigating to an app URL.
  const artifactButton = (attachmentId: string, label: ReactNode, title?: string, local = false, lookup?: () => void) => {
    const open = lookup ?? onOpenAttachment ?? artifactLinks?.open;
    if (!open) return <span className={MARKDOWN_LINK}>{label}</span>;
    return (
      <Button
        variant="plain"
        nativeClick
        // An artifact link opens from its place in the prose.
        type="button"
        title={title}
        className={cn('inline text-left', MARKDOWN_LINK)}
        onPointerDown={local ? (event) => event.stopPropagation() : undefined}
        onPointerUp={local ? (event) => event.stopPropagation() : undefined}
        onClick={() => open(attachmentId)}
      >
        {label}
      </Button>
    );
  };
  const renderer = documentMode ? DOCUMENT_MARKDOWN[documentMode] : authored ? AUTHORED_MARKDOWN : hardBreaks ? HARD_BREAK_MARKDOWN : MESSAGE_MARKDOWN;
  return renderer(children, {
    ...(chips && { 'vis-chip': ({ index }: { index: number }) => <>{chips[index]}</> }),
    a: ({ children, href, title, node }) => {
      if (inlinePreview) return <span>{children}</span>;
      if (documentMode && node?.children.some(child => child.type === 'element' && child.tagName === 'img')) {
        if (href && /^https?:/i.test(href)) return <a href={href} target="_blank" rel="noreferrer">{children}</a>;
        const path = href && fileSource && imagePath(fileSource.path, href);
        return path && openPath ? <Button variant="plain" onClick={() => openPath(path)}>{children}</Button> : <>{children}</>;
      }
      // A link to a file shows `name · L12`, as the TUI does (contract file-links.json).
      // `JustifiedProse` splits a link across lines: each part then shows only its own text.
      const whole = hastText(node);
      const shown = extractText(children);
      const isPart = shown !== '' && shown !== whole && whole.includes(shown);
      const text = isPart ? shown : whole;
      const sid = href && linkedSessionId(href);
      if (sid) return <SessionLink sid={sid} label={text} />;
      const file = turn && href && fileOfHref(turn.files, href);
      if (file) return turn.link(file, text, !isPart || whole.startsWith(shown));
      const label = (!isPart && href && fileLinkLabel(href, text)) ||
        // Code inside a link belongs to that link, also when it names a file of the turn.
        (turn && typeof children !== 'string' ? <TurnFilesContext.Provider value={null}>{children}</TurnFilesContext.Provider> : children);
      const local = href && isLocalHref(href);
      const attachmentId =
        attachmentIdFromHref(href ?? '') ||
        (local ? artifactLinks?.byName.get(href) : undefined);
      if (attachmentId) return artifactButton(attachmentId, label, title, Boolean(local));
      const location = href && fileLocation(href);
      if (location) {
        if (local && artifactLinks?.openByName && !location.line && !location.path.includes('/')) {
          return <FileUrlLink path={location.path} label={label} openPath={(path) => {
            artifactLinks.openByName?.(path, () => openPath?.(path));
          }} />;
        }
        return <FileUrlLink path={location.path} label={label} openPath={openPath} line={location.line} />;
      }
      if (!href || local || /^\/(?!\/)/.test(href)) return <span>{label}</span>;
      // A link to GitHub shows its mark. A short bare URL stays whole; one that the author
      // marked, `<url>` or `[url](url)`, gets its short name. A long URL is always short.
      const isMarked = !node?.properties?.dataBare;
      return <WebLink href={href} label={repeatsUrl(text, href) ? text : label} title={title} isShortened={isMarked} hasMark={!isPart || whole.startsWith(shown)} />;
    },
    // A model names the image it attached by the path it wrote, which is on the
    // gateway host. Only a web image loads here; a session artifact opens in the reader.
    // Send no Referer: image hosts with hotlink protection (Fandom and others) answer 404
    // to a foreign app origin, but serve the same URL without one.
    img: ({ src, alt, title, node, width, height }) => {
      if (inlinePreview) return <span>{alt || 'image'}</span>;
      const source = typeof src === 'string' ? src : '';
      const path = fileSource && imagePath(fileSource.path, source);
      if (fileSource && path) return <DocumentImage {...fileSource} path={path} alt={alt ?? ''} title={title} width={width} height={height} />;
      if (node?.properties?.dataDocumentImage && /^https?:/i.test(source))
        return <DocumentPicture src={source} alt={alt ?? ''} title={title} width={width} height={height} />;
      if (/^https?:/i.test(source))
        return (
          <img
            src={source}
            alt={alt ?? ''}
            title={title}
            referrerPolicy="no-referrer"
            className={
              node?.properties?.dataStandalone ? FIGURE_IMAGE_CLASS : INLINE_IMAGE_CLASS
            }
          />
        );
      const name = localFilename(source);
      const attachmentId =
        attachmentIdFromHref(source) ||
        artifactLinks?.byName.get(source) ||
        (name ? artifactLinks?.byName.get(name) : undefined);
      const label = alt || name || 'image';
      if (attachmentId) return artifactButton(attachmentId, label, title, true);
      if (name && artifactLinks?.openByName && (isLocalHref(source) || /^\/(?!\/)/.test(source))) {
        return artifactButton('', label, title, true, () => artifactLinks.openByName?.(name));
      }
      return <span className="text-dialog-hint">{label}</span>;
    },
    blockquote: ({ children: quote }) => (
      <blockquote
        className={`${compact ? 'my-(--layout-sm) pl-(--layout-md)' : 'my-(--layout-md) pl-(--layout-lg)'} ${BLOCK_LOOK.quote}`}
      >
        {quote}
      </blockquote>
    ),
    code: ({ children: inline, node }) => (
      <InlineCode whole={hastText(node)}>{inline}</InlineCode>
    ),
    h1: ({ children: heading1 }) => (
      <h1
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-xs) mt-(--layout-md) type-group', 'mb-(--layout-compact) mt-(--layout-lg) type-message', `mb-(--layout-sm) mt-(--layout-xxl) ${HEADING_TYPE.heading1}`)} ${MARKDOWN_LOOK.heading1}`}
      >
        {heading1}
      </h1>
    ),
    h2: ({ children: heading2, node }) => node?.properties?.dataImageRow ? (
      <h2 aria-level={headingLevel} className={imageRowClass(node.properties.dataImageRow)}>{heading2}</h2>
    ) : (
      <h2
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-xs) mt-(--layout-md) type-group', 'mb-(--layout-xs) mt-(--layout-wide) type-heading', `mb-(--layout-compact) mt-(--layout-xl) ${HEADING_TYPE.heading2}`)} ${MARKDOWN_LOOK.heading2}`}
      >
        {heading2}
      </h2>
    ),
    h3: ({ children: heading3 }) => (
      <h3
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-control) type-description-compact', 'mb-(--layout-xs) mt-(--layout-md) type-section', `mb-(--layout-xs) mt-(--layout-lg) ${HEADING_TYPE.heading3}`)} ${MARKDOWN_LOOK.heading3}`}
      >
        {heading3}
      </h3>
    ),
    h4: ({ children: heading4 }) => (
      <h4
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-sm) type-description-compact', 'mb-(--layout-hairline) mt-(--layout-control) type-section', `mb-(--layout-xs) mt-(--layout-wide) ${HEADING_TYPE.heading4}`)} ${MARKDOWN_LOOK.heading4}`}
      >
        {heading4}
      </h4>
    ),
    h5: ({ children: heading5 }) => (
      <h5
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-sm) type-eyebrow casing-heading spacing-band', 'mb-(--layout-hairline) mt-(--layout-control) type-group', `mb-(--layout-xs) mt-(--layout-md) ${HEADING_TYPE.heading5}`)} ${MARKDOWN_LOOK.heading5}`}
      >
        {heading5}
      </h5>
    ),
    h6: ({ children: heading6 }) => (
      <h6
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-sm) type-eyebrow', 'mb-(--layout-hairline) mt-(--layout-control) type-description-compact', `mb-(--layout-xs) mt-(--layout-md) ${HEADING_TYPE.heading6}`)} ${MARKDOWN_LOOK.heading6}`}
      >
        {heading6}
      </h6>
    ),
    hr: () => null,
    // A task item shows its box in the marker column, as the TUI shows `[✓]`.
    li: ({ children: item, className, value }) => (
      <JustifiedProse
        as="li"
        value={typeof value === 'number' ? value : undefined}
        enabled={!nested}
        className={`my-(--layout-hairline) ${runningText} ${className?.includes('task-list-item') ? 'before:!content-none' : ''}`}
      >
        {item}
      </JustifiedProse>
    ),
    // A task of a list: the box shows its state, and a screen reader reads it as
    // a checkbox that a person cannot change.
    input: ({ type, checked }) =>
      type === 'checkbox' ? (
        <span
          role="checkbox"
          aria-checked={Boolean(checked)}
          aria-disabled="true"
          aria-label={checked ? 'Done' : 'Not done'}
          className={`absolute left-0 top-[0.25lh] inline-flex size-[1.5ch] items-center justify-center border border-field-edge ${checked ? 'bg-accent text-accent-foreground' : 'opacity-(--secondary-opacity)'}`}
        >
          {checked && <CheckIcon aria-hidden="true" className={iconSize.mark} />}
        </span>
      ) : null,
    ol: ({ children: list, node, start }) => {
      // The markers share one column, so the widest number in the list sizes it:
      // "9." fits three characters, "10." four and "100." five.
      const items = node?.children.filter((child) => child.type === 'element').length ?? 0;
      const last = (start ?? 1) + Math.max(items - 1, 0);
      return (
        <ol
          start={start}
          role="list"
          style={{ '--marker-column': `${String(last).length + 2}ch` } as CSSProperties}
          className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} markdown-list space-y-(--layout-hairline) mouse:pl-(--layout-xs)`}
        >
          {list}
        </ol>
      );
    },
    p: ({ children: paragraph, node }) => {
      const paragraphClass = `${compact ? 'my-(--layout-sm)' : 'my-(--layout-control)'} ${runningText}`;
      if (node?.properties?.dataImageRow) return <p className={imageRowClass(node.properties.dataImageRow)}>{paragraph}</p>;
      if (node?.properties?.dataDocumentParagraph) {
        const align = node.properties.align;
        return (
          <p className={cn('my-(--layout-control)', align === 'center' ? 'text-center' : align === 'right' ? 'text-right' : 'text-left')}>
            {paragraph}
          </p>
        );
      }
      if (documentMode) return <p>{paragraph}</p>;
      if ((authored || (justifyHardBreaks && hardBreaks)) && !nested) {
        const lines: ReactNode[][] = [[]];
        for (const part of Children.toArray(paragraph)) {
          if (isValidElement(part) && part.type === 'br') {
            lines.push([]);
          } else {
            const line = lines[lines.length - 1];
            // The Markdown break also carries a newline text node; its line is
            // already represented by the next paragraph, not a leading space.
            line.push(
              typeof part === 'string' && lines.length > 1 && !line.length
                ? part.replace(/^\r?\n/, '')
                : part,
            );
          }
        }
        if (lines.length > 1)
          return (
            <div className={paragraphClass}>
              {keyed(lines, (line) => line.filter((part) => typeof part === 'string').join('')).map(({ item: line, key }) => (
                authored && isLiteralLine(extractText(line)) ? (
                  <p key={key} className={`my-0 ${LITERAL_LINE}`}>{asTyped(line)}</p>
                ) : (
                  <JustifiedProse key={key} className={`my-0 min-h-[1lh] ${runningText}`}>
                    {line}
                  </JustifiedProse>
                )
              ))}
            </div>
          );
        if (authored && isLiteralLine(extractText(paragraph))) return <p className={`my-(--layout-control) ${LITERAL_LINE}`}>{asTyped(Children.toArray(paragraph))}</p>;
      }
      return (
        <JustifiedProse enabled={!nested} className={paragraphClass}>
          {paragraph}
        </JustifiedProse>
      );
    },
    pre: ({ children: codeNode, node }) => {
      const raw = extractText(codeNode).replace(/\n$/, '');
      const language = codeLanguage(codeNode);
      if (inlinePreview && language.startsWith('vis-')) {
        return <SyntaxCodeBlock value={raw} language="text" compact={compact} frameless={nested} padded={!nested} />;
      }
      if (language === 'diff' || language === 'patch' || language === 'udiff') {
        return <DiffBlock value={stripMarks(raw)} compact={compact} frameless={nested} />;
      }
      // A CSV/TSV artifact is DATA: `attach` fences it as `vis-table` and
      // both surfaces paint a real grid — the TUI's table dialog, this table.
      if (language === 'vis-table') {
        return <DataTable body={stripMarks(raw)} compact={compact} frameless={nested} />;
      }
      // A `mermaid` fence is a PICTURE: the TUI draws it with box-drawing
      // glyphs, this surface draws the same source as an SVG with Pele.
      // Anything Pele cannot draw falls back to the fence text.
      if (
        language.toLowerCase() === 'mermaid' ||
        (!language && /^\s*sequenceDiagram[ \t]*\r?\n/.test(raw))
      ) {
        // Markdown also emits a code node at EOF, before the closing fence arrives.
        if (streaming && node?.position) {
          const { start, end } = node.position;
          const block = children.slice(start.offset, end.offset);
          const marker = /^(`+|~+)/.exec(block)?.[0];
          const lastLine = block.slice(block.lastIndexOf('\n') + 1);
          const close = /^[> \t]*(`+|~+)[ \t]*$/.exec(lastLine)?.[1];
          if (marker && !close?.startsWith(marker)) {
            return <div className="type-trace-caption text-dialog-hint">Waiting for diagram…</div>;
          }
        }
        return (
          <MermaidBlock
            source={stripMarks(raw)}
            compact={compact}
            frameless={nested}
            fallback={
              <SyntaxCodeBlock
                value={raw}
                language={language}
                compact={compact}
                frameless={nested}
                padded={!nested}
              />
            }
          />
        );
      }
      // A PDF or a note is a DOCUMENT: it never reaches the model, and the
      // fence carries a descriptor only. The attachment rail below the block
      // already shows that artifact as an openable tile, so painting the
      // fence too put the same file on screen twice — the fence itself is
      // rendered as nothing.
      if (language === 'vis-doc') return null;
      // A picture fence names a file on the gateway host, which this app cannot load.
      // Like the TUI card, it is its own block with the name and size, apart from the prose.
      if (language === 'vis-image') {
        const picture = imageFence(stripMarks(raw));
        const attachmentId =
          artifactLinks?.byName.get(picture.name) ||
          artifactLinks?.byName.get(localFilename(picture.path));
        return (
          <div
            role="group"
            aria-label={picture.name}
            className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} border border-edge-strong bg-code px-(--layout-md) py-(--layout-sm) face-app type-trace-caption text-code-foreground`}
          >
            <div className="emphasis-heading">
              {attachmentId
                ? artifactButton(attachmentId, picture.name, undefined, true)
                : picture.name}
            </div>
            <div className="text-dialog-hint">{picture.meta}</div>
          </div>
        );
      }
      return (
        <SyntaxCodeBlock
          value={raw}
          language={language}
          compact={compact}
          frameless={nested}
          padded={!nested}
        />
      );
    },
    strong: ({ children: strong }) => <strong className={MARKDOWN_LOOK.strong}>{strong}</strong>,
    table: ({ children: table }) => (
      <div
        role="region"
        aria-label="Table"
        data-table-frame
        tabIndex={0}
        className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} max-w-full overflow-x-auto overscroll-x-contain border border-edge-strong`}
      >
        {/* The table sits on the SAME step as the surrounding prose — hardcoding
            `type-trace-detail` made a tool result's table one step BIGGER than the compact
            code blocks (`type-trace-caption`) in the very same card.
            A CELL IS NOT RUNNING PROSE. Links can carry `break-all`,
            which gives the auto layout a one-character column it is free to starve.
            the auto layout is free to starve. Measured at 390px: the file column got
            58px of a 366px bubble and painted `manifest.json` down six lines, while
            the scroller around this table had nothing left to scroll. Word-break goes
            back to `normal` here — the inherited `overflow-wrap: break-word` still
            breaks a token too long for a line of its own — so a column asks for the
            width its content needs and a wide table reaches for the scroller. */}
        {/* The scroll viewport owns the frame; separate cell borders stay inside
            it in WebKit, including the bottom edge and partly visible columns. */}
        <table
          className={`w-full border-separate border-spacing-0 ${compact ? 'type-trace-caption' : 'type-answer'} [&_a]:[word-break:normal] [&_code]:[word-break:normal]`}
        >
          {table}
        </table>
      </div>
    ),
    // `align-top`: one wrapping cell makes the whole row tall, and middle-aligned
    // neighbours then float in the middle of that emptiness. Rows read as rows
    // when every cell starts on the first line.
    td: ({ children: cell }) => (
      <td
        className={`${compact ? 'px-(--layout-compact) py-(--layout-xs)' : 'px-(--layout-sm) py-(--layout-compact)'} border-r border-t border-edge text-left align-top last:border-r-0`}
      >
        {cell}
      </td>
    ),
    th: ({ children: cell }) => (
      <th
        className={`${compact ? 'px-(--layout-compact) py-(--layout-xs)' : 'px-(--layout-sm) py-(--layout-compact)'} border-r border-edge bg-code text-left align-top emphasis-heading last:border-r-0`}
      >
        {cell}
      </th>
    ),
    ul: ({ children: list }) => (
      <ul
        role="list"
        className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} markdown-list space-y-(--layout-hairline) mouse:pl-(--layout-xs)`}
      >
        {list}
      </ul>
    ),
  });
});

/**
 * The pieces of a text that grows by appending. A closed piece keeps its text and its
 * key, so its render stays. A text that changes in another way is one piece again.
 */
function useMarkdownPieces(text: string): readonly SplitPiece[] {
  const [split, setSplit] = useState(() => wholeSplit(text));
  let current = split;
  if (split.text !== text) {
    current = advanceSplit(split, text, blockStartsOf);
    setSplit(current);
  }
  return current.pieces;
}

/**
 * A STREAMED ANSWER RENDERS ONLY ITS OPEN BLOCKS AGAIN. Each flush of a stream used to
 * parse and render the whole answer, so a long answer lagged more with each flush. The
 * text renders in pieces of whole top-level blocks (see `advanceSplit`). A closed piece
 * keeps its props, so memo skips it. Only the last piece parses again.
 */
export const Markdown = memo(function Markdown({
  children,
  searchPart,
  searchText,
  ...options
}: MarkdownOptions & { children: string; searchPart?: string; searchText?: boolean }) {
  const pieces = useMarkdownPieces(options.authored ? authoredMarkdown(children) : children);
  const language = textLanguage(children);
  return (
    <ProseLanguage value={language}>
      <div lang={language} data-markdown="" data-search-parts={searchPart} data-search-text={searchText ? '' : undefined} className="min-w-0 break-words [&>:first-child]:mt-0 [&>:last-child]:mb-0">
        {pieces.map((piece, index) => (
          <Fragment key={piece.start}>
            {/* The whole text also separates its blocks with a newline. */}
            {index > 0 && '\n'}
            <MarkdownPiece {...options}>{piece.text}</MarkdownPiece>
          </Fragment>
        ))}
      </div>
    </ProseLanguage>
  );
});

function extractText(node: ReactNode): string {
  if (typeof node === 'string' || typeof node === 'number') return String(node);
  if (Array.isArray(node)) return node.map(extractText).join('');
  if (node && typeof node === 'object' && 'props' in node) {
    return extractText((node as { props: { children?: ReactNode } }).props.children);
  }
  return '';
}

function codeLanguage(node: ReactNode): string {
  if (!isValidElement<{ className?: string }>(node)) return '';
  return /(?:^|\s)language-([^\s]+)/.exec(node.props.className ?? '')?.[1] ?? '';
}

const INLINE_MARK = /[*_`~[]/;

/**
 * ONE LINE A HUMAN WROTE, WITH ITS MARKS — `code`, **bold**, _italic_, ~~struck~~.
 *
 * It renders no element of its own, so the row that carries it keeps its layout,
 * its size and its colour and a mark only changes the WORDS. Block markdown has
 * no inline meaning — a heading, a fence, a list or a table would fight the row
 * it sits in — so the element list is CLOSED and anything else is unwrapped to
 * its text. Links are inert unless the caller explicitly enables summary links;
 * that mode admits only HTTP(S) targets, never media or block elements.
 *
 * A string carrying no mark never reaches the parser at all — the same fast path
 * the terminal takes (`live_view/markdown-mark`), which is what makes this
 * affordable once per table cell.
 */
export const InlineMarkdown = memo(function InlineMarkdown({
  children,
  links = false,
}: {
  children: string;
  links?: boolean;
}) {
  if (!links && !INLINE_MARK.test(children)) return <>{children}</>;
  return (links ? INLINE_LINK_MARKDOWN : INLINE_MARKDOWN)(children, {
    p: ({ children: content }) => <>{content}</>,
    strong: ({ children: content }) => <strong className="emphasis-strong">{content}</strong>,
    em: ({ children: content }) => <em>{content}</em>,
    del: ({ children: content }) => <del>{content}</del>,
    // The code span inherits the line's font size.
    code: ({ children: code }) => <code className={MARKDOWN_LOOK.code}>{code}</code>,
    a: ({ children: label, href }) =>
      href && /^https?:\/\//i.test(href) ? (
        <a
          href={href}
          className="emphasis-label text-inherit underline underline-offset-3 hover:text-code-result"
          target="_blank"
          rel="noopener noreferrer"
          onClick={(event) => event.stopPropagation()}
        >
          {label}
        </a>
      ) : (
        <>{label}</>
      ),
  });
});

export function LocalAttachmentPreview({ children }: { children: ReactNode }) {
  return (
    <InlinePreview.Provider value>
      <ArtifactLinkContext.Provider value={null}>{children}</ArtifactLinkContext.Provider>
    </InlinePreview.Provider>
  );
}
