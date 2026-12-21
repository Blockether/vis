import type { ComponentProps } from 'react';
import { Clock } from 'lucide-react';
import { cn } from '@/lib/utils';
import { IconText } from './icon-text';

export function TimeLabel({ clock, divided, children, className, ...props }: ComponentProps<'span'> & {
  clock?: boolean;
  divided?: boolean;
}) {
  const style = cn('face-app type-trace-detail emphasis-regular figures-table whitespace-nowrap', className);
  if (!clock) return <span {...props} className={style}>{children}</span>;
  return (
    <IconText as="time" {...props} className={cn(style, 'text-code-duration',
      divided && 'border-l border-code-duration/40 pl-(--layout-sm)')}>
      <Clock aria-hidden="true" className="size-3.5" />
      {children}
    </IconText>
  );
}
