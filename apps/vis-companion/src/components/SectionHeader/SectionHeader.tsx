import { useLayoutEffect, useRef, type MouseEventHandler, type ReactNode } from 'react';
import { HEADER_TRAIL } from '@/lib/ui/navigator-style';

/**
 * Project headings share the navigation row height.
 * A lower rule separates each sticky heading from the content below.
 */
const HEADER_BAND = 'project-row-height row-reach items-stretch z-10';

/**
 * A row's disclosure sits just inside its separate menu cell. A small end inset
 * pulls the disclosure right and gives the pressable slab (including its status and
 * timestamp) that width, without moving the menu or shrinking either hit target.
 * Touch has no menu cell, so there the disclosure ends on the shared edge.
 */
const LIST_TRAIL = 'flex shrink-0 items-stretch gap-(--layout-gap) self-stretch pr-(--layout-fixed-7) mouse:gap-(--layout-control) mouse:pr-(--layout-hairline)';

/**
 * One heading, standing in the band that carries the boundary (`HEADER_BAND`).
 *
 * Its border remains the same in every fold state. In light mode, the chevron alone
 * shows which projects are open; other themes also tint an expanded header. Every
 * session is in a project, so the list has ONE kind of section.
 *
 * A SECTION'S OWN CONTROLS OWN ITS TRAILING EDGE, AND A PAGER IS NOT ONE OF THEM.
 * Reported over the project header while the pager stood on that edge: a paged project
 * put its plus and its menu in the middle of the band while an unpaged one kept them
 * flush right, so the same two buttons sat at two distances from the same screen edge.
 * The steps stand over the SET they move instead — the bands over a project's groups,
 * the page over its sessions (`SetHeader`) — which leaves this band one shape, and the
 * row menu last on it, paged or not.
 */
export function SectionHeader({
  children,
  isSelected = false,
  onContextMenu,
}: {
  children: ReactNode;
  isExpanded?: boolean;
  /** The project is in a Shift or Command selection. The band stays opaque, because it is sticky. */
  isSelected?: boolean;
  /** A pointer's secondary click opens the band's own menu, the same one as its `⋯`. */
  onContextMenu?: MouseEventHandler<HTMLElement>;
}) {
  const headerRef = useRef<HTMLElement>(null);
  useLayoutEffect(() => {
    const header = headerRef.current;
    const project = header?.closest<HTMLElement>('[data-project-root]');
    if (!header || !project) return;
    // Keep sticky set headings below the project's measured height.
    const measure = () => project.style.setProperty('--project-header-height', `${header.offsetHeight}px`);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(header);
    return () => {
      observer.disconnect();
      project.style.removeProperty('--project-header-height');
    };
  }, []);
  return (
    <header
      ref={headerRef}
      className={`${HEADER_BAND} group/header sticky top-0 flex ${
        isSelected
          ? 'bg-[color-mix(in_srgb,var(--color-accent)_15%,var(--color-project-header))] [--row-hover:color-mix(in_srgb,var(--color-accent)_20%,var(--color-project-header))]'
          : 'bg-panel [--row-hover:color-mix(in_srgb,var(--palette-fg)_5%,var(--color-panel))]'
      } mouse:focus-within:bg-hover mouse:has-[[aria-haspopup=dialog][aria-expanded=true]]:bg-hover`}
      onContextMenu={onContextMenu}
    >
      {children}
    </header>
  );
}

/**
 * The trailing half of a row: what it REPORTS, then what it OFFERS.
 *
 * It owns the right edge of every row in the list — headers and session rows alike —
 * which is why no row pads that side itself. A machine header padded its own right
 * edge while the project header one row below it ended flush, so the two `⋯` that were
 * finally the same button still sat at two different distances from the same screen
 * edge; the session rows below them then ran their disclosure flush to the screen, a
 * third distance. One component decides all of it now, on every header and every row:
 * the cluster keeps the trailing edge even where a pager stands, and the pager takes
 * the cell just inside it.
 *
 * A row stretches its trailing target through its height. A header instead centres its
 * compact controls through the full band, so neither is pinned to the title's first line.
 */
export function HeaderActions({
  children,
  align = 'stretch',
}: {
  children: ReactNode;
  align?: 'center' | 'stretch';
}) {
  return <span className={align === 'center' ? HEADER_TRAIL : LIST_TRAIL}>{children}</span>;
}
