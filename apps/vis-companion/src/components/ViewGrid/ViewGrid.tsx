import { type HTMLAttributes } from 'react';
import type { ViewGridLayout } from '@/lib/view';
import { GRID_COLUMN_LIMIT, GRID_TRACK, LAYOUT_GAP } from '@/lib/view-layout';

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
