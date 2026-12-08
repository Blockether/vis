import { cva } from 'class-variance-authority';

export const dropdownMenuContentVariants = cva('', {
  variants: {
    size: {
      default: 'min-h-0 flex-1 touch-pan-y overflow-y-auto overscroll-contain [&>*:last-child]:border-b-0',
      sm: 'w-[min(14rem,calc(100vw-1.5rem))] overflow-y-auto overscroll-contain rounded-none border border-dialog-edge bg-panel p-1 font-mono text-ui text-white shadow-float',
    },
  },
  defaultVariants: { size: 'default' },
});

export const dropdownMenuLabelText = 'px-3 py-2 font-mono text-chip font-bold uppercase tracking-[0.08em]';

// loud -> default, quiet -> muted, accent -> accent.
export const dropdownMenuLabelVariants = cva('', {
  variants: {
    variant: {
      default: 'border-b border-edge-strong bg-dialog-title text-dialog-title-foreground',
      muted: 'border-b border-edge-strong bg-panel-2 text-dialog-hint',
      accent: 'border-b border-accent bg-accent text-accent-foreground',
    },
    hasClose: {
      true: 'flex min-h-12 shrink-0 items-stretch mouse:min-h-9',
      false: 'truncate',
    },
  },
  compoundVariants: [
    { hasClose: false, variant: ['default', 'muted'], class: dropdownMenuLabelText },
    { hasClose: false, variant: 'accent', class: 'px-3 py-2 font-mono text-ui font-bold' },
  ],
  defaultVariants: { variant: 'default', hasClose: false },
});

// default -> default, danger -> destructive. Back keeps the submenu return row.
export const dropdownMenuItemVariants = cva('', {
  variants: {
    variant: { default: null, destructive: null, back: null },
    size: {
      default: 'group/menu-item flex min-h-11 items-center gap-2 pl-3 pt-2 text-left transition-colors duration-150 focus-visible:outline-none disabled:cursor-default disabled:opacity-50 motion-reduce:transition-none mouse:min-h-9',
      sm: 'flex min-h-10 w-full items-center gap-2 rounded-none px-2 text-left outline-none focus-visible:bg-hover mouse:min-h-7',
    },
    hasAction: { true: null, false: null },
  },
  compoundVariants: [
    { size: 'default', variant: 'default', class: 'focus-visible:bg-hover' },
    { size: 'default', variant: 'destructive', class: 'focus-visible:bg-err-surface' },
    // The border takes 1px of the bottom padding so a centered badge stays on a whole pixel.
    { size: 'default', hasAction: false, class: 'w-full border-b border-edge pb-[7px] pr-3' },
    { size: 'default', hasAction: true, class: 'min-w-0 flex-1 pb-2 pr-0.5' },
    { size: 'sm', variant: ['default', 'destructive'], class: 'py-1.5 enabled:hover:bg-hover disabled:opacity-50' },
    { size: 'sm', variant: 'default', class: 'text-white' },
    { size: 'sm', variant: 'destructive', class: 'text-err-ink' },
    { size: 'sm', variant: 'back', class: 'text-dialog-hint hover:bg-hover' },
  ],
  defaultVariants: { variant: 'default', size: 'default', hasAction: false },
});

export const dropdownMenuItemIconVariants = cva('shrink-0', {
  variants: {
    variant: {
      default: 'text-dialog-hint mouse:group-hover/menu-item:text-accent-ink',
      destructive: 'text-err-ink',
      back: null,
    },
  },
  defaultVariants: { variant: 'default' },
});

export const dropdownMenuItemTitleVariants = cva('block min-w-0 truncate font-mono text-ui font-bold', {
  variants: {
    variant: {
      default: 'text-white mouse:group-hover/menu-item:text-accent-ink',
      destructive: 'text-err-ink',
      back: null,
    },
    hasNote: { true: null, false: 'flex-1' },
  },
  defaultVariants: { variant: 'default', hasNote: false },
});
