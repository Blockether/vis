import { cva } from 'class-variance-authority';
import type { ButtonHTMLAttributes, ReactNode, Ref } from 'react';

import { cn } from '@/lib/utils';
import { CloseIcon } from '../icons';
import { Button } from './button';
import { iconSize } from './classes';
import { inlineChip } from './inline-chip-variants';

type Face = 'tab' | 'chip';
type Action = ButtonHTMLAttributes<HTMLButtonElement> & { nativeClick?: boolean };

const box = cva('', {
  variants: {
    face: {
      tab: 'flex max-w-48 shrink-0 items-stretch border-r border-edge-strong text-dialog-hint',
      chip: inlineChip({ editing: true, split: true }),
    },
    selected: { true: '', false: '' },
  },
  compoundVariants: [{ face: 'tab', selected: true, className: 'bg-accent' }],
});

const name = cva('items-center gap-(--layout-xs)', {
  variants: {
    face: {
      // The same space on both sides keeps the name in the middle of its fill.
      tab: 'flex min-w-0 px-(--layout-sm) face-app type-control-caption emphasis-heading focus-visible:outline-none focus-visible:ring-(length:--vis-focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge',
      chip: 'inline-flex h-4 pl-(--layout-compact) pr-(--layout-sm) hover:text-dialog-foreground',
    },
    selected: { true: 'bg-accent text-accent-foreground', false: '' },
  },
  compoundVariants: [{ face: 'tab', selected: false, className: 'hover:text-white' }],
});

const rule = cva('h-(--layout-sm) w-px shrink-0 self-center', {
  variants: {
    face: { tab: '', chip: 'bg-code-duration/40' },
    selected: { true: 'bg-accent-foreground/40', false: '' },
  },
  compoundVariants: [{ face: 'tab', selected: false, className: 'bg-dialog-hint/40' }],
});

const cross = cva('shrink-0 items-center hover:opacity-(--vis-hover-opacity)', {
  variants: {
    face: {
      tab: 'flex w-9 mouse:w-auto justify-end pl-(--layout-xs) pr-tab-cross focus-visible:outline-none focus-visible:ring-(length:--vis-focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge',
      chip: 'inline-flex h-4 w-6 mouse:w-(--layout-lg) justify-center',
    },
  },
});

/** Only the glyph changes the fill. The hit area keeps the background of its label. */
function CloseMark({ inverted }: { inverted: boolean }) {
  return <CloseIcon className={cn(iconSize.chip, inverted
    ? 'group-hover/close:bg-accent-foreground group-hover/close:text-accent'
    : 'group-hover/close:bg-accent group-hover/close:text-accent-foreground')} />;
}

export function CloseAction({ face, selected = false, className, ...props }: Action & {
  face: Face;
  selected?: boolean;
  'aria-label': string;
}) {
  return (
    <>
      <span aria-hidden="true" data-close-rule className={rule({ face, selected })} />
      <Button variant="plain" title={props['aria-label']} {...props} className={cn(
        'group/close', cross({ face }), selected && 'text-accent-foreground', className,
      )}>
        <CloseMark inverted={selected} />
      </Button>
    </>
  );
}

/** A name that opens something and a cross that closes it: a tab of a bar or a chip in a text. */
export function Closable({ face, icon, label, selected = false, open, close, action, ref }: {
  face: Face;
  /** The mark before the name. The component sets its size. */
  icon: ReactNode;
  label: string;
  /** Only for a tab: this tab shows its content now. */
  selected?: boolean;
  action?: ReactNode;
  /** The button with the name. */
  open: Action;
  /** The button with the cross. It has no visible word, so it needs a label. */
  close: Action & { 'aria-label': string };
  ref?: Ref<HTMLSpanElement>;
}) {
  const tab = face === 'tab' ? { role: 'tab', 'aria-selected': selected, tabIndex: selected ? 0 : -1 } : {};
  return (
    <span ref={ref} data-slot="closable" className={box({ face, selected })}>
      <Button variant="plain" {...tab} {...open} className={cn(name({ face, selected }), open.className)}>
        <span aria-hidden="true" className="contents [&_svg]:size-(--vis-icon-chip) [&_svg]:shrink-0">{icon}</span>
        <span className={cn('truncate', face === 'tab' ? 'min-w-0' : 'max-w-[46vw]')}>{label}</span>
      </Button>
      {action}
      <CloseAction face={face} selected={selected} {...close} />
    </span>
  );
}
