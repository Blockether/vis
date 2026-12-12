import { useId, type ReactNode } from 'react';
import { cn } from '@/lib/utils';

type Choice = { id: string; label: string; hint?: string };

export function Tabs({ label, choices, selected, onSelect, children, className, panelClassName }: {
  label?: string;
  choices: readonly Choice[];
  selected?: string;
  onSelect: (id: string) => void;
  children: ReactNode;
  /** A screen that owns the layout of the whole tab set passes the column it needs. */
  className?: string;
  /** The panel that holds the chosen tab; a screen that scrolls inside it sizes it here. */
  panelClassName?: string;
}) {
  const id = useId();
  const selectedAt = choices.findIndex((choice) => choice.id === selected);
  return (
    <div data-slot="tabs" className={cn('min-w-0 space-y-3', className)}>
      <div role="tablist" aria-label={label || 'Tabs'} className="flex gap-1 overflow-x-auto border-b border-edge-strong">
        {choices.map((choice, index) => (
          <button
            key={choice.id}
            id={`${id}-${index}`}
            type="button"
            role="tab"
            aria-selected={index === selectedAt}
            aria-controls={index === selectedAt ? id : undefined}
            tabIndex={index === selectedAt ? 0 : -1}
            title={choice.hint}
            className={cn('app-focus-ring shrink-0 border-b border-transparent px-3 py-2 font-mono text-ui text-dialog-hint hover:bg-hover', index === selectedAt && 'border-accent text-fg')}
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
            {choice.label}
          </button>
        ))}
      </div>
      {selectedAt >= 0 && (
        <div id={id} role="tabpanel" className={cn('min-w-0', panelClassName)} aria-labelledby={`${id}-${selectedAt}`}>
          {children}
        </div>
      )}
    </div>
  );
}
