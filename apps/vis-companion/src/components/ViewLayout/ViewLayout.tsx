import { useId, type HTMLAttributes, type ReactNode } from 'react';
import type { ViewFlexLayout, ViewGridLayout } from '@/lib/view';
import { GRID_COLUMN_LIMIT, GRID_TRACK, LAYOUT_GAP } from '@/lib/view-layout';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { PROSE } from '@/components/Text/Text';

export function ViewFlex({
  direction = 'column', is_wrapping, gap = 'md', align = 'stretch', justify = 'start',
  className = '', style, ...props
}: HTMLAttributes<HTMLDivElement> & Partial<ViewFlexLayout>) {
  const scrolls = direction === 'row' && !is_wrapping;
  const main = justify === 'between' ? 'space-between' : justify === 'start' || justify === 'end' ? `flex-${justify}` : justify;
  return (
    <div
      {...props}
      data-view-layout="flex"
      className={`flex min-w-0 [overflow-wrap:anywhere] ${scrolls ? 'overflow-x-auto' : ''} ${className}`}
      style={{
        ...style,
        flexDirection: direction,
        flexWrap: is_wrapping ? 'wrap' : 'nowrap',
        gap: LAYOUT_GAP[gap],
        alignItems: align === 'start' || align === 'end' ? `flex-${align}` : align,
        justifyContent: scrolls && (justify === 'center' || justify === 'end') ? `safe ${main}` : main,
      }}
    />
  );
}

export function ViewGrid({
  columns = GRID_COLUMN_LIMIT, min_width = 'md', gap = 'md', className = '', style, ...props
}: HTMLAttributes<HTMLDivElement> & ViewGridLayout) {
  const space = LAYOUT_GAP[gap];
  const minimum = GRID_TRACK[min_width];
  const width = `max(${minimum}, calc((100% - ${columns - 1} * ${space}) / ${columns}))`;
  return (
    <div
      {...props}
      data-view-layout="grid"
      className={`grid min-w-0 items-start [overflow-wrap:anywhere] [&>*]:min-w-0 ${className}`}
      style={{ ...style, gap: space, gridTemplateColumns: `repeat(auto-fill, minmax(min(100%, ${width}), 1fr))` }}
    />
  );
}

export function ViewSection({ label, description, icon, children }: {
  label?: string; description?: string; icon?: ReactNode; children: ReactNode;
}) {
  const heading = useId();
  return (
    <section aria-labelledby={label ? heading : undefined} className="min-w-0 space-y-(--layout-md) rounded-none border border-edge-strong bg-panel px-(--layout-lg) py-(--layout-md)">
      {(label || icon || description) && (
        <header className="space-y-(--layout-hairline)">
          {label ? <h3 id={heading} className="flex items-center gap-(--layout-gap) type-copy emphasis-heading text-white">{icon}{label}</h3> : icon}
          {description && <p className="type-detail text-dialog-hint">{description}</p>}
        </header>
      )}
      {children}
    </section>
  );
}

export function ViewCollapsible({ label, description, icon, isOpen, onToggle, children }: {
  label: ReactNode; description?: string; icon?: ReactNode; isOpen: boolean;
  onToggle: () => void; children: ReactNode;
}) {
  const id = useId();
  return (
    <div className="min-w-0 rounded-none border border-edge-strong">
      <CollapsibleTrigger aria-controls={id} open={isOpen} inlineChevron variant="branch" size="lg" className="justify-between px-(--layout-lg) py-(--layout-md) [&>svg:last-child]:mt-(--layout-hairline) [&>svg:last-child]:self-start" onClick={onToggle}>
        <span className="min-w-0">
          <span className="flex items-center gap-(--layout-gap)">{icon}{label}</span>
          {description && <span className="block type-detail emphasis-regular text-dialog-hint">{description}</span>}
        </span>
      </CollapsibleTrigger>
      <CollapsibleContent id={id} open={isOpen} className="border-t border-edge-strong px-(--layout-lg) py-(--layout-md)">{children}</CollapsibleContent>
    </div>
  );
}

/** Shared section typography; callers keep plain text or inline Markdown semantics. */
export function ViewHeading({
  level = 3,
  children,
}: {
  level?: 1 | 2 | 3 | 4 | 5 | 6;
  children: ReactNode;
}) {
  const Heading = `h${level}` as 'h1' | 'h2' | 'h3' | 'h4' | 'h5' | 'h6';
  return (
    <Heading
      className={`face-app emphasis-strong text-white ${level === 1 ? 'type-head' : level === 2 ? 'type-subhead' : 'type-title'}`}
    >
      {children}
    </Heading>
  );
}

/** Readable view prose; use a div when the caller supplies block Markdown. */
export function ViewParagraph({
  as: Tag = 'p',
  children,
}: {
  as?: 'p' | 'div';
  children: ReactNode;
}) {
  return <Tag className={`face-app type-copy text-white ${PROSE}`}>{children}</Tag>;
}
