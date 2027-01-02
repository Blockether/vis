import type { ReactNode } from 'react';
import { Button, type ButtonAction } from '@/components/Button';
import { CloseIcon } from '@/components/Icons';
import { iconSize } from '@/lib/ui/classes';
import { inlineChip } from '@/lib/ui/inline-chip-variants';
import { cn } from '@/lib/utils';

export type ChipProps = Omit<ButtonAction, 'aria-label' | 'onClick'> & {
  children: ReactNode;
  className?: string;
  /** Without this action the label is static or supplies its own preview control. */
  onClick?: ButtonAction['onClick'];
  leadingIcon?: ReactNode;
  'aria-label'?: string;
  removeLabel: string;
  onRemove: ButtonAction['onClick'];
  size?: 'default' | 'inline';
};

/** Only the cross removes the item. Keep preview controls outside its button. */
export function Chip({
  children, leadingIcon, size = 'default', removeLabel, onRemove,
  disabled, nativeClick, onMouseDown, onClick, className, title, 'aria-label': label,
}: ChipProps) {
  const inline = size === 'inline';
  const shared = { disabled, nativeClick, onMouseDown };
  return (
    <span data-slot="chip" aria-disabled={disabled || undefined} data-shaped={!inline || undefined} className={cn(
      inline ? inlineChip({ editing: true, split: true }) : 'inline-flex max-w-full min-h-(--layout-control-height) bg-accent-surface text-accent-ink type-ui emphasis-strong',
      'min-w-0 items-stretch border-0 py-0',
      disabled && 'opacity-(--disabled-action-opacity)',
      className,
    )}>
      {onClick ? (
        <Button variant="plain" {...shared} onClick={onClick} title={title} aria-label={label} leadingIcon={leadingIcon} className={cn(
          'app-focus-ring relative inline-flex min-w-0 items-center gap-(--layout-xs) enabled:hover:underline enabled:active:opacity-(--hover-opacity)',
          inline ? 'px-(--layout-xs)' : 'px-(--layout-button-inset) sm:px-(--layout-button-wide-inset) pointer-coarse:vertical-target',
        )}>
          <span className="truncate">{children}</span>
        </Button>
      ) : (
        <span title={title} className="inline-flex min-w-0 items-center gap-(--layout-xs) px-(--layout-xs)">
          {leadingIcon}
          {typeof children === 'string' ? <bdi className="truncate" title={title ?? children}>{children}</bdi> : children}
        </span>
      )}
      <span data-slot="chip-remove" className={cn(
        'inline-flex shrink-0 bg-accent text-accent-foreground transition-colors motion-reduce:transition-none',
        !disabled && 'hover:bg-err-surface hover:text-err-ink active:bg-err-surface active:text-err-ink',
        inline ? 'w-6 mouse:w-(--layout-lg)' : 'w-(--layout-control-height)',
      )}>
        <Button variant="plain" {...shared} aria-label={removeLabel} title={removeLabel} onClick={onRemove}
          className={cn('app-focus-ring relative grid w-full place-items-center', !inline && 'pointer-coarse:vertical-target')}>
          <CloseIcon className={inline ? iconSize.chip : iconSize.mark} />
        </Button>
      </span>
    </span>
  );
}
