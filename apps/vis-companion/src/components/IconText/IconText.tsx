import type { HTMLAttributes } from 'react';
import { cn } from '@/lib/utils';

export function IconText({ as: Tag = 'span', className, ...props }: HTMLAttributes<HTMLElement> & {
  as?: 'span' | 'time';
}) {
  // The text gives the baseline, so a row that aligns on baselines keeps the icon from lifting it.
  return <Tag data-slot="icon-text" {...props} className={cn('inline-flex shrink-0 items-baseline gap-(--layout-xs) whitespace-nowrap figures-table [&>svg]:self-center', className)} />;
}
