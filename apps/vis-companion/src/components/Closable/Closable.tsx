import { cva } from 'class-variance-authority';
import type { ButtonHTMLAttributes, ReactNode, Ref } from 'react';

import { cn } from '@/lib/utils';
import { workspaceTabClass } from '@/lib/ui/session-bar';
import { CloseIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { inlineChip } from '@/lib/ui/inline-chip-variants';

type Face = 'tab' | 'chip';
type Action = ButtonHTMLAttributes<HTMLButtonElement> & { nativeClick?: boolean };

const box = cva('', {
  variants: {
    face: {
      tab: 'flex max-w-48 shrink-0 items-stretch text-dialog-hint',
      chip: inlineChip({ editing: true, split: true }),
    },
    selected: { true: '', false: '' },
  },
  compoundVariants: [{ face: 'tab', selected: true, className: 'bg-accent' }],
});

const name = cva('items-center gap-(--layout-xs)', {
  variants: {
    face: {
      tab: [workspaceTabClass, 'flex min-w-0 app-focus-ring'],
      chip: 'hover:text-dialog-foreground',
    },
    selected: { true: 'bg-accent text-accent-foreground', false: '' },
  },
  compoundVariants: [{ face: 'tab', selected: false, className: 'hover:text-white' }],
});

const cross = cva('group/close shrink-0 items-center justify-center', {
  variants: {
    face: {
      tab: 'relative flex pr-(--layout-compact) pointer-coarse:after:absolute pointer-coarse:after:inset-y-0 pointer-coarse:after:right-0 pointer-coarse:after:w-9 focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge',
      chip: 'inline-flex h-4 w-6 mouse:w-(--layout-lg) hover:opacity-(--hover-opacity)',
    },
    selected: { true: '', false: '' },
  },
  compoundVariants: [
    { face: 'tab', selected: true, className: 'text-accent-foreground hover:text-[color:color-mix(in_oklab,var(--palette-err)_60%,var(--color-accent-foreground))]' },
    { face: 'tab', selected: false, className: 'text-dialog-hint hover:text-err-ink' },
  ],
});

/** A file tab keeps one background across its name and close action. */
function CloseMark({ face }: { face: Face }) {
  return <CloseIcon className={cn(face === 'tab' ? iconSize.action : iconSize.chip,
    face === 'chip' && 'group-hover/close:bg-accent group-hover/close:text-accent-foreground')} />;
}

export function CloseAction({ face, selected = false, className, ...props }: Action & {
  face: Face;
  selected?: boolean;
  'aria-label': string;
}) {
  return (
    <>
      {face === 'chip' && (
        <span aria-hidden="true" data-close-rule className="h-(--layout-sm) w-px shrink-0 self-center bg-code-duration/40" />
      )}
      <Button variant="plain" title={props['aria-label']} {...props} className={cn(cross({ face, selected }), className)}>
        <CloseMark face={face} />
      </Button>
    </>
  );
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
      <Button variant={face === 'chip' ? 'chip' : 'plain'} size={face === 'chip' ? 'inline' : 'default'}
        {...tab} {...open} className={cn(name({ face, selected }), open.className)}>
        <span aria-hidden="true" className={cn('contents [&_svg]:shrink-0', face === 'tab'
          ? '[&_svg]:size-(--icon-row)' : '[&_svg]:size-(--icon-chip)')}>{icon}</span>
        <span className={cn('truncate', face === 'tab' ? 'min-w-0' : 'max-w-[46vw]')}>{label}</span>
      </Button>
      <CloseAction face={face} selected={selected} {...close} />
    </span>
  );
}
