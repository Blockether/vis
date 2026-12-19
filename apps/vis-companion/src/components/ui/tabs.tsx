import { useId, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from './button';

type Choice = { id: string; label: string; icon?: ReactNode; hint?: string };

export function Tabs({ label, choices, selected, onSelect, children, className, panelClassName, bar, digest = false }: {
  digest?: boolean;
  label?: string;
  choices: readonly Choice[];
  selected?: string;
  onSelect: (id: string) => void;
  children: ReactNode;
  /** A screen that owns the layout of the whole tab set passes the column it needs. */
  className?: string;
  /** The panel that holds the chosen tab; a screen that scrolls inside it sizes it here. */
  panelClassName?: string;
  bar?: { className: string; tabClassName?: string; actions?: ReactNode };
}) {
  const id = useId();
  const selectedAt = choices.findIndex((choice) => choice.id === selected);
  // Keep the panel mounted when a live step gains its first operation.
  const plain = digest && choices.length === 0;
  const list = (
    <div role="tablist" aria-label={label || 'Tabs'} className={cn(
      'flex min-w-0 overflow-x-auto',
      bar ? 'flex-1' : 'gap-1 border-b border-edge-strong',
      digest && 'gap-1 @lg:gap-5',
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
          data-tab-id={digest ? choice.id : undefined}
          data-disclosure-toggle={digest || undefined}
          aria-label={digest ? choice.label : undefined}
          title={choice.hint}
          className={cn(
            'app-focus-ring shrink-0 font-mono text-ui',
            !digest && 'px-3',
            choice.icon && 'inline-flex items-center gap-1.5',
            choice.icon ? 'hover:[&_svg]:text-accent-ink' : 'hover:text-accent-ink',
            bar?.tabClassName,
            bar
              ? index === selectedAt
                ? 'bg-accent font-bold text-accent-foreground'
                : 'text-dialog-hint'
              : cn('border-b border-transparent text-dialog-hint', !digest && 'py-2', index === selectedAt && 'border-accent text-fg'),
            digest && 'min-h-12 flex-auto flex-col justify-center gap-1 p-0 text-meta leading-3.5 @xs:text-ui @lg:min-h-7 @lg:flex-none @lg:flex-row @lg:gap-1.5',
            digest && index === selectedAt && 'border-current font-semibold',
            digest && choice.id === 'failures' && 'text-err-ink',
            digest && choice.id === 'activity' && choices.length > 1 &&
              'relative after:absolute after:top-1/4 after:-right-0.5 after:h-1/2 after:border-r after:border-edge-strong @lg:after:-right-2.5',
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
          {digest ? <span className="inline-flex h-3.5 items-center">{choice.label}</span> : choice.label}
        </ButtonBase>
      ))}
    </div>
  );
  return (
    <div data-slot="tabs" className={cn('min-w-0 space-y-3', digest && '@container', className)}>
      {plain ? null : bar ? <header className={bar.className}>{list}{bar.actions}</header> : list}
      {(plain || selectedAt >= 0) && (
        <div id={id} role={plain ? undefined : 'tabpanel'} className={cn('min-w-0', panelClassName)} aria-labelledby={plain ? undefined : `${id}-${selectedAt}`}>
          {children}
        </div>
      )}
    </div>
  );
}
