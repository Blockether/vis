import { type HTMLAttributes } from 'react';
import type { ViewFlexLayout } from '@/lib/view';
import { LAYOUT_GAP } from '@/lib/view-layout';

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
