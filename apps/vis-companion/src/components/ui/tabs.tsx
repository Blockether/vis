import { useId, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from './button';
import { toggleGroupItemVariants } from './toggle-group-variants';

type Choice = { id: string; label: string; icon?: ReactNode; hint?: string };

export function Tabs({ label, choices, selected, onSelect, children, className, panelClassName, bar, segmented }: {
  segmented?: boolean;
  label?: string;
  choices: readonly Choice[];
  selected?: string;
  onSelect: (id: string) => void;
  children: ReactNode;
  /** A screen that owns the layout of the whole tab set passes the column it needs. */
  className?: string;
  /** The panel that holds the chosen tab; a screen that scrolls inside it sizes it here. */
  panelClassName?: string;
  bar?: { className: string; actions: ReactNode };
}) {
  const id = useId();
  const selectedAt = choices.findIndex((choice) => choice.id === selected);
  const list = (
    <div role="tablist" aria-label={label || 'Tabs'} className={cn(
      'flex min-w-0 overflow-x-auto',
      segmented ? 'px-3 py-2 sm:px-4' : bar ? 'flex-1' : 'gap-1 border-b border-edge-strong',
    )}>
      {choices.map((choice, index) => (
        <ButtonBase
          key={choice.id}
          id={`${id}-${index}`}
          type="button"
          role="tab"
          aria-selected={index === selectedAt}
          aria-controls={index === selectedAt ? id : undefined}
          tabIndex={index === selectedAt ? 0 : -1}
          title={choice.hint}
          className={segmented ? cn(
            toggleGroupItemVariants({ variant: 'segments', pressed: index === selectedAt }),
            'm-0 flex-1 rounded-full mx-1',
          ) : cn(
            'app-focus-ring shrink-0 px-3 font-mono text-ui',
            choice.icon && 'inline-flex items-center gap-1.5',
            bar
              ? index === selectedAt
                ? 'bg-accent font-bold text-accent-foreground'
                : 'text-dialog-hint hover:bg-hover hover:text-white'
              : cn('border-b border-transparent py-2 text-dialog-hint hover:bg-hover', index === selectedAt && 'border-accent text-fg'),
          )}
          onClick={() => onSelect(choice.id)}
          onKeyDown={(event) => {
            const last = choices.length - 1;
            let next: number;
            switch (event.key) {
              case 'ArrowLeft': next = index === 0 ? last : index - 1; break;
              case 'ArrowRight': next = index === last ? 0 : index + 1; break;
              case 'Home': next = 0; break;
              case 'End': next = last; break;
              default: return;
            }
            event.preventDefault();
            event.currentTarget.ownerDocument.getElementById(`${id}-${next}`)?.focus();
            onSelect(choices[next].id);
          }}
        >
          {choice.icon}
          {choice.label}
        </ButtonBase>
      ))}
    </div>
  );
  return (
    <div data-slot="tabs" className={cn('min-w-0 space-y-3', className)}>
      {bar ? <header className={bar.className}>{list}{bar.actions}</header> : list}
      {selectedAt >= 0 && (
        <div id={id} role="tabpanel" className={cn('min-w-0', panelClassName)} aria-labelledby={`${id}-${selectedAt}`}>
          {children}
        </div>
      )}
    </div>
  );
}
