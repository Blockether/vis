import { LIST_MARK } from '@/lib/ui/navigator-style';
import { SectionHeader } from '@/components/SectionHeader/SectionHeader';

// Same frames as the session transcript's spinner and the TUI's
// `paint-content-loading!` — one vocabulary for "working" across the product.
// Two placeholder projects with ragged title widths: an even grid reads as a
// rendered table, a ragged one reads as text that has not arrived yet.
const SKELETON_GROUPS = [
  ['w-3/5', 'w-2/5', 'w-1/2'],
  ['w-1/2', 'w-2/3'],
];

// The list has nothing to paint yet. Two rules keep this honest:
//
// 1. Colour: the previous skeleton was drawn in panel tints — and `--palette-panel2`
//    EQUALS `--palette-surface` in the shipped themes (light: both #faf3eb), so it
//    rendered as invisible boxes. Bars use `--color-muted`, a mid grey that
//    separates from every gateway surface, and the Braille spinner says it in
//    words — the same one the transcript and the TUI use.
// 2. GEOMETRY: a placeholder that is not the exact height of the thing it
//    stands for makes the whole list jump when data lands. The skeleton mirrors
//    the compact 36px mouse project header and the session rows' density steps.
//    Each bar is centred inside an INVISIBLE glyph of the real type step, so its
//    line box — not a bare decorative bar — determines the same vertical rhythm.
// 3. ONE OWNER PER SEAM. The filter owns the line above the list, each skeleton
//    header owns the line below itself, sibling rows own their internal lines,
//    and the rows wrapper closes the Space. No top border or negative margin is
//    needed, so loading and loaded states cannot stack adjacent rules.
function SkeletonBar({
  type,
  width,
  baz,
  tone,
}: {
  type: string;
  width: string;
  baz: string;
  tone: string;
}) {
  return (
    <span className={`grid ${width}`}>
      <span className={`col-start-1 row-start-1 invisible face-app ${type}`}>&nbsp;</span>
      <span className={`col-start-1 row-start-1 self-center ${baz} ${tone}`} />
    </span>
  );
}

export function NavigatorSkeleton() {
  return (
    <div role="status" aria-live="polite" aria-label="Loading sessions">
      <div className="animate-pulse motion-reduce:animate-none" aria-hidden="true">
        {SKELETON_GROUPS.map((rows, group) => (
          <div key={group}>
            {/* The header band and the rows of the list, so nothing moves when the sessions arrive. */}
            <SectionHeader>
              <span className="flex min-w-0 flex-1 items-center py-(--layout-xs) pl-(--layout-gutter) pr-(--layout-xs)">
                <span className={`mr-(--layout-gap) ${LIST_MARK}`}><span className="size-(--icon-mark) bg-muted/25" /></span>
                <SkeletonBar type="type-navigation-detail" width="w-28" baz="h-2.5" tone="bg-muted/40" />
              </span>
            </SectionHeader>
            <div>
              {rows.map((width, row) => (
                <div
                  key={row}
                  data-skeleton-row
                  className="mx-(--layout-gutter) flex session-row-height items-center gap-(--layout-xs) py-(--layout-xs) pl-layout-rail-wide pr-(--layout-lg) mouse:py-0 mouse:pr-(--layout-sm)"
                >
                  <span className="min-w-0 flex-1">
                    <SkeletonBar type="type-navigation-detail" width={width} baz="h-2.5" tone="bg-muted/30" />
                  </span>
                  <span className="shrink-0 mouse:hidden">
                    <SkeletonBar type="type-navigation-caption" width="w-6" baz="h-1.5" tone="bg-muted/25" />
                  </span>
                </div>
              ))}
            </div>
          </div>
        ))}
      </div>
    </div>
  );
}
