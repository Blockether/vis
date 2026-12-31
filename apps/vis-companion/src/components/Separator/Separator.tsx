import { cn } from '@/lib/utils';

type SeparatorProps = {
  orientation?: 'vertical' | 'horizontal';
  decorative?: boolean;
  className?: string;
  title?: string;
};

/** A rule between controls or groups. Decorative rules stay out of the accessibility tree. */
export function Separator({ orientation = 'vertical', decorative, className, ...props }: SeparatorProps) {
  const horizontal = orientation === 'horizontal';
  const style = cn('pointer-events-none shrink-0 self-center', horizontal
    ? 'm-0 w-full border-0 border-t border-edge-strong'
    : 'h-3.5 border-l border-field-edge', className);
  if (horizontal && !decorative) return <hr {...props} data-slot="separator" className={style} />;
  return (
    <span {...props} data-slot="separator" className={style} aria-hidden={decorative}
      role={decorative ? undefined : 'separator'} aria-orientation={decorative ? undefined : orientation} />
  );
}
