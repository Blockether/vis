import { useContext, type ComponentPropsWithRef } from 'react';
import { ButtonBase } from '@/components/Button/Button';
import { ChoiceLayout } from '@/components/Item/item-context';
import { cn } from '@/lib/utils';

export function Radio({ checked, onCheckedChange, className, children, onKeyDown, ...props }:
  Omit<ComponentPropsWithRef<'button'>, 'onClick'> & { checked: boolean; onCheckedChange?: () => void }) {
  const row = useContext(ChoiceLayout);
  const mark = <span aria-hidden="true" className="flex h-[1lh] shrink-0 items-center">{checked ? '●' : '○'}</span>;
  return (
    <ButtonBase {...props} type="button" role="radio" aria-checked={checked} data-slot="radio"
      className={cn(row?.frame ?? 'inline-flex min-h-(--layout-choice-height) items-center gap-(--layout-gap) face-app type-ui disabled:text-muted', className)}
      onClick={onCheckedChange}
      onKeyDown={event => {
        onKeyDown?.(event);
        if (event.defaultPrevented) return;
        const step = event.key === 'ArrowRight' || event.key === 'ArrowDown' ? 1
          : event.key === 'ArrowLeft' || event.key === 'ArrowUp' ? -1 : 0;
        const group = event.currentTarget.closest('[role="radiogroup"]');
        if (!group || !step) return;
        const options = [...group.querySelectorAll<HTMLButtonElement>('[data-slot="radio"]:enabled')];
        const next = options[(options.indexOf(event.currentTarget) + step + options.length) % options.length];
        event.preventDefault();
        next?.focus();
        next?.click();
      }}>
      {row ? row.render(mark) : <>{mark}{children}</>}
    </ButtonBase>
  );
}
