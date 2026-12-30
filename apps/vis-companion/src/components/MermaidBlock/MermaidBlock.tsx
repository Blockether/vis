import { memo, useEffect, useRef, useState, useSyncExternalStore, type ReactNode } from 'react';
import { render as renderDiagram } from 'pele';
import { watchTypography } from '@/lib/typography';
import { canvasPngBlob } from '@/lib/image-file';
import { AppIcon, ImageIcon, FullScreenIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { ImageViewer } from '@/components/ImageViewer/ImageViewer';
import { CopyButton } from '@/components/CopyButton/CopyButton';

// A `mermaid` fence is a PICTURE, and both surfaces paint it as one: the TUI
// ranks and draws the flowchart with box-drawing glyphs,
// this component hands the same source to Pele and shows the SVG it draws.
//
// Pele renders synchronously, so each source and font pair is drawn once and kept: a block
// that mounts again (scrolling, a new message, a session switch) paints its
// cached picture in the first frame. Colours are CSS variables, so a new palette
// needs no new drawing. Bundle Pele with chat so an open tab never needs
// to fetch a diagram chunk from a previous build.

type Drawing = { svg: string } | { failed: true };

/** Drawings kept per source and font; a long transcript re-mounts its blocks often. */
const DRAWING_CACHE_SIZE = 200;

/** Pixels per diagram unit in a copied picture: sharp on a Retina paste target. */
const PICTURE_SCALE = 2;
/** iOS refuses a canvas above about 16.7 million pixels; stay under it. */
const PICTURE_MAX_PIXELS = 16_000_000;

const drawings = new Map<string, Drawing>();
/** Each drawing needs ids of its own: two diagrams share one document. */
let sequence = 0;

function diagramFamily() {
  return getComputedStyle(document.documentElement).getPropertyValue('--diagram-family').trim() || undefined;
}

function diagramSize() {
  return parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--diagram-size')) || undefined;
}

/** The cached drawing of a source, or a new one. A failure is cached too. */
function drawDiagram(source: string, family: string | undefined, size: number | undefined): Drawing {
  const key = JSON.stringify([source, family, size]);
  const cached = drawings.get(key);
  if (cached) {
    drawings.delete(key);
    drawings.set(key, cached);
    return cached;
  }
  let drawing: Drawing;
  try {
    sequence += 1;
    const { svg } = renderDiagram(source, {
      fontFamily: family,
      fontFamilyMono: family,
      fontSize: size,
      idPrefix: `vis-diagram-${sequence}-`,
      // A diagram arrives with model output in it: no links and no remote images.
      links: false,
      images: false,
    });
    // Pele gives decision diamonds the same fill as tasks. Keep the distinction in PNGs too.
    drawing = {
      svg: svg.replace(/(<polygon\b[^>]*?fill=")var\(--_s\)"/gu, '$1var(--_a)"'),
    };
  } catch {
    drawing = { failed: true };
  }
  drawings.set(key, drawing);
  if (drawings.size > DRAWING_CACHE_SIZE) {
    const oldest = drawings.keys().next().value;
    if (oldest !== undefined) drawings.delete(oldest);
  }
  return drawing;
}

/**
 * The SVG with every Pele colour variable replaced by its live value. An SVG
 * drawn as an image cannot see the page's CSS, so it would fall back to Pele's
 * own default palette.
 */
function bakeColors(svg: string, block: Element): string {
  const style = getComputedStyle(block);
  return svg.replace(
    /var\((--pele-[a-z0-9-]+),([^)]*)\)/gu,
    (_match, name: string, fallback: string) =>
      (style.getPropertyValue(name).trim() || fallback).replace(/"/gu, "'"),
  );
}

function diagramImage(svg: string, block: Element) {
  const root = new DOMParser().parseFromString(bakeColors(svg, block), 'image/svg+xml').documentElement;
  const box = (root.getAttribute('viewBox') ?? '').split(/[\s,]+/u).map(Number);
  const width = box[2] > 0 ? box[2] : Number.parseFloat(root.getAttribute('width') ?? '') || 800;
  const height = box[3] > 0 ? box[3] : Number.parseFloat(root.getAttribute('height') ?? '') || 600;
  root.setAttribute('width', String(width));
  root.setAttribute('height', String(height));
  root.style.backgroundColor = getComputedStyle(block).getPropertyValue('--pele-bg').trim();
  const src = `data:image/svg+xml;charset=utf-8,${encodeURIComponent(new XMLSerializer().serializeToString(root))}`;
  return { src, width, height };
}

async function diagramPng(svg: string, block: Element): Promise<Blob> {
  const { src, width, height } = diagramImage(svg, block);
  const image = new Image();
  image.src = src;
  await image.decode();
  const scale = Math.min(PICTURE_SCALE, Math.sqrt(PICTURE_MAX_PIXELS / (width * height)));
  const canvas = document.createElement('canvas');
  canvas.width = Math.max(1, Math.round(width * scale));
  canvas.height = Math.max(1, Math.round(height * scale));
  const context = canvas.getContext('2d');
  if (!context) throw new Error('Could not prepare the picture.');
  context.fillStyle = getComputedStyle(block).getPropertyValue('--pele-bg').trim() || getComputedStyle(block).getPropertyValue('--absolute-white').trim();
  context.fillRect(0, 0, canvas.width, canvas.height);
  context.drawImage(image, 0, 0, canvas.width, canvas.height);
  return canvasPngBlob(canvas);
}

const diagramTheme = 'overflow-hidden bg-code [--pele-accent:var(--color-accent)] [--pele-bg:var(--color-code)] [--pele-border:var(--color-muted)] [--pele-fg:var(--color-code-foreground)] [--pele-font-mono:var(--diagram-face)] [--pele-font:var(--diagram-face)] [--pele-line:var(--color-muted)] [--pele-muted:var(--color-muted)] [--pele-surface-alt:var(--color-accent-surface)] [--pele-surface:var(--color-code-ok)]';

export const MermaidBlock = memo(function MermaidBlock({
  source,
  compact,
  frameless = false,
  fallback,
}: {
  /** The fence body, mermaid source as the author wrote it. */
  source: string;
  compact: boolean;
  /** Keep the spacing but drop the frame: an enclosing card already draws one. */
  frameless?: boolean;
  /** What to paint when Pele cannot draw this fence — the source itself. */
  fallback: ReactNode;
}) {
  const [expanded, setExpanded] = useState<string | null>(null);
  const block = useRef<HTMLDivElement>(null);
  const [fontsReady, setFontsReady] = useState(() => document.fonts?.status !== 'loading');
  useEffect(() => {
    if (fontsReady) return;
    void document.fonts.ready.then(() => setFontsReady(true));
  }, [fontsReady]);

  const family = useSyncExternalStore(watchTypography, diagramFamily);
  const size = useSyncExternalStore(watchTypography, diagramSize);
  if (!fontsReady) return null;
  const drawing = drawDiagram(source, family, size);
  if ('failed' in drawing) return <>{fallback}</>;

  const copies = (
    <>
      <CopyButton
        fixedIcon={<ImageIcon className="size-(--icon-action)" />}
        title="Copy diagram as PNG"
        type="image/png"
        value={async () => {
          if (!block.current) throw new Error('The diagram is gone.');
          return diagramPng(drawing.svg, block.current);
        }}
        label="Copy diagram as image"
      />
      <CopyButton fixedIcon={<AppIcon name="code" className="size-(--icon-action)" />} value={source} label="Copy diagram source" />
    </>
  );

  return (
    <div
      ref={block}
      className={`${diagramTheme} ${
        compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'
      } ${frameless ? '' : 'border border-code-edge'}`}
      data-mermaid-block=""
    >
      {!frameless && (
        <div className="flex items-center gap-(--layout-lg) mx-(--layout-sm) mt-(--layout-sm)">
          {copies}
          <Button
            variant="ghost"
            size="icon-roomy"
            className="ml-auto"
            title="Open diagram full screen"
            aria-label="Open diagram full screen"
            aria-haspopup="dialog"
            onClick={() => {
              if (block.current) setExpanded(diagramImage(drawing.svg, block.current).src);
            }}
          >
            <FullScreenIcon className="size-(--icon-action)" />
          </Button>
        </div>
      )}
      <div
        className={`max-w-full px-(--layout-md) ${
          compact ? 'py-(--layout-sm)' : 'py-(--layout-control)'
        } [&>svg]:mx-auto [&>svg]:h-auto [&>svg]:w-auto [&>svg]:max-w-[min(100%,40rem)]! [&>svg]:max-h-[min(36svh,18rem)]`}
        role="img"
        aria-label="Diagram"
        // Pele escapes every label and filters links and styles; links and
        // images are off, and the markup is the SVG it just drew from this fence.
        dangerouslySetInnerHTML={{ __html: drawing.svg }}
      />
      {expanded && (
        <ImageViewer src={expanded} name="Diagram" within="app" onClose={() => setExpanded(null)} />
      )}
    </div>
  );
});
