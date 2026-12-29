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
      tab: 'group/closable flex max-w-48 shrink-0 items-stretch border-r border-edge-strong text-dialog-hint',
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
      tab: 'flex min-w-0 px-(--layout-sm) face-app type-control-caption emphasis-heading focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent-edge',
      chip: 'inline-flex h-4 pl-(--layout-compact) pr-(--layout-sm) hover:text-dialog-foreground',
    },
    selected: { true: 'bg-accent text-accent-foreground', false: '' },
  },
  compoundVariants: [{ face: 'tab', selected: false, className: 'hover:text-white' }],
});

const HOVER_ONLY =
  'mouse:opacity-0 mouse:group-hover/closable:opacity-100 mouse:group-focus-within/closable:opacity-100';

const rule = cva('h-3 w-px shrink-0 self-center', {
  variants: {
    face: { tab: '', chip: 'bg-code-duration/40' },
    selected: { true: 'bg-accent-foreground/40', false: '' },
  },
  compoundVariants: [{ face: 'tab', selected: false, className: ['bg-dialog-hint/40', HOVER_ONLY] }],
});

const cross = cva('items-center justify-center hover:opacity-80', {
  variants: {
    face: {
      // A square cell: as wide as the bar is high.
      tab: 'flex w-9 shrink-0 focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent-edge mouse:w-8',
      chip: 'inline-flex h-4 min-w-6',
    },
    selected: { true: '', false: '' },
  },
  compoundVariants: [
    { face: 'tab', selected: false, className: HOVER_ONLY },
  ],
});

/** Only the glyph changes the fill. The hit area keeps the background of its label. */
export function CloseMark({ inverted = false }: { inverted?: boolean }) {
  return <CloseIcon className={cn(iconSize.chip, inverted
    ? 'bg-accent-foreground text-accent'
    : 'bg-accent text-accent-foreground')} />;
}

/** A name that opens something and a cross that closes it: a tab of a bar or a chip in a text. */
export function Closable({ face, icon, label, selected = false, open, close, ref }: {
  face: Face;
  /** The mark before the name. The component sets its size. */
  icon: ReactNode;
  label: string;
  /** Only for a tab: this tab shows its content now. */
  selected?: boolean;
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
      <span aria-hidden="true" data-close-rule className={rule({ face, selected })} />
      <Button variant="plain" title={close['aria-label']} {...close} className={cn(cross({ face, selected }), close.className)}>
        <CloseMark inverted={selected} />
      </Button>
    </span>
  );
}
