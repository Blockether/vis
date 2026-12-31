import { Separator } from '@/components/Separator/Separator';
import type { ComponentProps } from 'react';
import { Clock } from 'lucide-react';
import { cn } from '@/lib/utils';
import { IconText } from '@/components/IconText/IconText';

export function TimeLabel({ clock, divided, transcript, inheritTypography, children, className, ...props }: ComponentProps<'span'> & {
  transcript?: boolean;
  inheritTypography?: boolean;
  clock?: boolean;
  divided?: boolean;
}) {
  const style = cn('figures-table whitespace-nowrap',
    !inheritTypography && ['face-app emphasis-regular', transcript ? 'type-turn-meta' : 'type-trace-detail'],
    className);
  if (!clock) return <span data-slot="time-label" {...props} className={style}>{children}</span>;
  return (
    <IconText as="time" data-slot="time-label" {...props} className={cn(style, 'text-code-duration')}>
      {divided && <Separator decorative className="mr-(--layout-xs)" />}
      <Clock aria-hidden="true" className="size-(--icon-row)" />
      {children}
    </IconText>
  );
}
