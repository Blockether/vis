import type { HTMLAttributes } from 'react';
import { cn } from '@/lib/utils';

export function IconText({ as: Tag = 'span', className, ...props }: HTMLAttributes<HTMLElement> & {
  as?: 'span' | 'time';
}) {
  return <Tag {...props} className={cn('inline-flex shrink-0 items-center gap-(--layout-xs) whitespace-nowrap figures-table', className)} />;
}
