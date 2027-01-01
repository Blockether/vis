import { useEffect, useRef, useState, type ReactNode } from 'react';
import { mediaCarouselClass, mediaTileFrameClass, type PictureSize } from '@/lib/media-frame';
import { itemStarts, useDragScroll } from '@/lib/drag-scroll';
import { ImageGallery } from '@/components/ImageViewer/ImageGallery';
import { ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { cn } from '@/lib/utils';

/**
 * Several pictures as one row that scrolls sideways.
 *
 * The name of each picture is in the viewer that a tap opens. The line under the
 * row says what the whole group is — `3 images · 1.2MB` — and holds the arrows.
 *
 * The carousel is also the GALLERY: every picture in it registers with
 * {@link ImageGallery}, so opening one tile can walk to the others with the
 * arrow keys instead of closing the viewer once per picture.
 */
export function MediaCarousel({ summary, children }: { summary: string; children: ReactNode }) {
  const stripRef = useRef<HTMLDivElement>(null);
  useDragScroll(stripRef);
  const [room, setRoom] = useState({ back: false, forward: false });
  const measure = () => {
    const strip = stripRef.current;
    if (!strip) return;
    const back = strip.scrollLeft > 1;
    const forward = strip.scrollLeft + strip.clientWidth < strip.scrollWidth - 1;
    setRoom((old) => (old.back === back && old.forward === forward ? old : { back, forward }));
  };
  // A new picture or a new column width changes what is out of view.
  useEffect(() => {
    measure();
    const strip = stripRef.current;
    if (!strip || typeof ResizeObserver === 'undefined') return;
    const watch = new ResizeObserver(measure);
    watch.observe(strip);
    // A picture takes its own width when it loads.
    for (const tile of strip.children) watch.observe(tile);
    return () => watch.disconnect();
  }, [children]);
  const move = (direction: 1 | -1) => {
    const strip = stripRef.current;
    if (!strip) return;
    // Stop at the start of a picture: WebKit does not snap a scroll that a script made.
    const { scrollLeft: from, clientWidth: view } = strip;
    const starts = itemStarts(strip);
    const tiles = [...strip.children] as HTMLElement[];
    const left = direction > 0
      // The first picture that is cut or out of view on the right.
      ? starts.find((start, at) => start > from + 1 && start + tiles[at].offsetWidth > from + view + 1)
      // One view back, or one picture when the previous one is wider than the view.
      : starts.find((start) => start >= from - view && start < from - 1) ?? starts.filter((start) => start < from - 1).at(-1);
    strip.scrollTo({ left: left ?? (direction > 0 ? strip.scrollWidth : 0) });
  };

  return (
    <div className="mt-(--layout-control) min-w-0 first:mt-0">
      <div ref={stripRef} role="group" aria-label={summary} className={mediaCarouselClass} onScroll={measure}>
        <ImageGallery>{children}</ImageGallery>
      </div>
      <div className="mt-(--layout-xs) flex min-w-0 items-center gap-(--layout-gap)">
        <p className="min-w-0 flex-1 truncate face-app type-media-badge text-footer-muted">{summary}</p>
        {/* The arrows keep their place when all pictures fit, so the row keeps its height. */}
        <div className={cn('flex shrink-0 icon-row', !room.back && !room.forward && 'invisible')}>
          <Button variant="plain" size="icon" aria-label="Previous images" title="Previous images" disabled={!room.back} onClick={() => move(-1)}>
            <ChevronIcon back />
          </Button>
          <Button variant="plain" size="icon" aria-label="Next images" title="Next images" disabled={!room.forward} onClick={() => move(1)}>
            <ChevronIcon />
          </Button>
        </div>
      </div>
    </div>
  );
}

/** ONE picture of a {@link MediaCarousel}: the plate's own paper and edge, and
 *  reserved before its bytes land for exactly the same reason the plate is. */
export function MediaTile({ size, children }: { size?: PictureSize | null; children: ReactNode }) {
  return (
    <div className={mediaTileFrameClass} style={size ? { aspectRatio: `${size.width} / ${size.height}` } : undefined}>
      {children}
    </div>
  );
}
