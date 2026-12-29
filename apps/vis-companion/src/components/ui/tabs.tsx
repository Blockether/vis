import { useId, useState, type ButtonHTMLAttributes, type ComponentPropsWithRef, type ReactNode, type Ref } from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from './button';

type Choice = { id: string; label: string; icon?: ReactNode; hint?: string; after?: ReactNode; events?: ButtonHTMLAttributes<HTMLButtonElement> };

// Keep the label and close button under one pointer state, independent of WebKit's CSS hover updates.
export function TabPair(props: ComponentPropsWithRef<'span'>) {
  const [inside, setInside] = useState(false);
  return <span {...props} data-hovered={inside || undefined}
    onPointerEnter={() => setInside(true)}
    onPointerLeave={event => {
      const { left, right, top, bottom } = event.currentTarget.getBoundingClientRect();
      if (event.clientX >= left && event.clientX < right && event.clientY >= top && event.clientY < bottom) return;
      setInside(false);
    }}
    onPointerCancel={() => setInside(false)} />;
}

/** Tab strips can also contain close buttons and other actions. */
export function TabList({ onActivate, ...props }: Omit<ComponentPropsWithRef<'div'>, 'onKeyDown' | 'role'> & {
  onActivate: (index: number) => void;
}) {
  return (
    <div {...props} role="tablist" onKeyDown={(event) => {
      if (event.defaultPrevented) return;
      const tabs = [...event.currentTarget.querySelectorAll<HTMLElement>('[role="tab"]')];
      const index = tabs.findIndex((tab) => tab === event.target);
      if (index < 0) return;
      const last = tabs.length - 1;
      let next: number;
      switch (event.key) {
        case 'ArrowLeft': next = index === 0 ? last : index - 1; break;
        case 'ArrowRight': next = index === last ? 0 : index + 1; break;
        case 'Home': next = 0; break;
        case 'End': next = last; break;
        default: return;
      }
      event.preventDefault();
      tabs[next].focus();
      onActivate(next);
    }} />
  );
}

export function Tabs({ label, choices, selected, onSelect, children, className, panelClassName, bar, digest = false, ref }: {
  ref?: Ref<HTMLDivElement>;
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
  bar?: { compact?: boolean; className: string; tabClassName?: string; actions?: ReactNode };
}) {
  const id = useId();
  const selectedAt = choices.findIndex((choice) => choice.id === selected);
  // Keep the panel mounted when a live step gains its first operation.
  const plain = digest && choices.length === 0;
  const list = (
    <TabList onActivate={(index) => onSelect(choices[index].id)} aria-label={label || 'Tabs'} className={cn(
      'flex min-w-0 overflow-x-auto',
      bar ? 'flex-1' : 'gap-(--layout-xs)',
      // The tabs of a step have no line below: the mark of the chosen tab is enough.
      !bar && !digest && 'border-b border-edge-strong',
      // Right under the sticky row of its step, and as wide as the code that scrolls under both.
      digest && 'sticky top-(--step-row-height) z-9 bg-ink bleed gap-(--layout-lg) @lg:gap-(--layout-xl)',
    )}>
      {choices.map((choice, index) => {
        const tab = <ButtonBase key={choice.id}
          {...choice.events}
          id={`${id}-${index}`}
          type="button"
          role="tab"
          data-slot="tab"
          aria-selected={index === selectedAt}
          aria-controls={index === selectedAt ? id : undefined}
          tabIndex={index === selectedAt ? 0 : -1}
          data-tab-id={digest ? choice.id : undefined}
          data-disclosure-toggle={digest || undefined}
          aria-label={digest ? choice.label : undefined}
          title={choice.hint}
          className={cn(
            'app-focus-ring shrink-0 face-app type-control-detail',
            !digest && 'px-(--layout-md)',
            choice.icon && 'inline-flex items-center gap-(--layout-compact)',
            // The chosen tab of a bar has the accent as its ground, so accent ink would vanish on it.
            !(bar && index === selectedAt) && (choice.icon ? 'hover:[&_svg]:text-accent-ink' : 'hover:text-accent-ink'),
            bar?.tabClassName,
            bar
              ? index === selectedAt
                ? 'bg-accent text-accent-foreground'
                : 'text-dialog-hint'
              : cn('border-b border-transparent text-dialog-hint', !digest && 'py-(--layout-sm)', index === selectedAt && 'border-accent text-fg'),
            digest && 'min-h-(--layout-digest-tab) flex-none flex-row gap-(--layout-xs) whitespace-nowrap @lg:min-h-(--layout-digest-tab-wide) p-0 type-digest-tab rhythm-row',
            digest && index === selectedAt && 'border-current',
            digest && index < choices.length - 1 &&
              'relative after:absolute after:top-1/2 after:-right-2 after:h-3 after:-translate-y-1/2 after:border-r after:border-edge-strong @lg:after:-right-2.5',
          )}
          onClick={() => onSelect(choice.id)}
        >
          {choice.icon}
          {digest ? <span className="inline-flex items-center">{choice.label}</span> : bar?.compact && choice.icon && index !== selectedAt
            ? <span className="@max-sm:sr-only">{choice.label}</span> : choice.label}
        </ButtonBase>;
        return choice.after ? <TabPair key={choice.id} className="flex shrink-0">{tab}{choice.after}</TabPair> : tab;
      })}
    </TabList>
  );
  return (
    <div ref={ref} data-slot="tabs" className={cn('min-w-0 space-y-(--layout-md)', digest && '@container', className)}>
      {plain ? null : bar ? <header className={bar.className}>{list}{bar.actions}</header> : list}
      {(plain || selectedAt >= 0) && (
        <div id={id} role={plain ? undefined : 'tabpanel'} className={cn('min-w-0', panelClassName)} aria-labelledby={plain ? undefined : `${id}-${selectedAt}`}>
          {children}
        </div>
      )}
    </div>
  );
}
