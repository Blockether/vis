import { cva } from 'class-variance-authority';

// Select lists, command menus and submenus share one surface and row size.
export const dropdownTrigger = 'rounded-none border-0 bg-transparent face-app type-control-detail emphasis-regular text-white enabled:hover:bg-transparent enabled:hover:text-accent-ink focus-visible:underline';
export const dropdownSurface = 'rounded-none border border-edge bg-menu face-app type-control-detail text-white shadow-float';
export const dropdownRow = 'flex min-h-(--layout-menu-row) shrink-0 select-none transition-colors motion-reduce:transition-none items-center gap-(--layout-menu-gap) px-(--layout-menu-inset) py-(--layout-menu-padding) text-left outline-none focus-visible:underline';

export const dropdownMenuContentVariants = cva('', {
  variants: {
    size: {
      default: 'min-h-0 flex-1 touch-pan-y overflow-y-auto overscroll-contain',
      sm: [dropdownSurface, 'w-[min(14rem,calc(100vw-1.5rem))] overflow-y-auto overscroll-contain'],
    },
  },
  defaultVariants: { size: 'default' },
});

export const dropdownMenuLabelText = 'px-(--layout-menu-inset) py-(--layout-xs) face-app type-control-badge emphasis-strong casing-heading spacing-group';

// loud -> default, quiet -> muted, accent -> accent.
export const dropdownMenuLabelVariants = cva('', {
  variants: {
    variant: {
      default: 'text-dialog-hint',
      muted: 'text-dialog-hint',
      accent: 'text-accent-ink',
    },
    hasClose: {
      true: 'flex min-h-(--layout-menu-action) shrink-0 items-stretch mouse:min-h-(--layout-menu-action)',
      false: 'truncate',
    },
  },
  compoundVariants: [
    { hasClose: false, variant: ['default', 'muted'], class: dropdownMenuLabelText },
    { hasClose: false, variant: 'accent', class: 'px-(--layout-menu-inset) py-(--layout-xs) face-app type-control-detail emphasis-strong' },
  ],
  defaultVariants: { variant: 'default', hasClose: false },
});

export const dropdownMenuItemVariants = cva([
  dropdownRow,
  'group/menu-item disabled:opacity-(--vis-disabled-item-opacity)',
  'aria-checked:bg-accent aria-checked:text-accent-foreground aria-[current=true]:bg-accent aria-[current=true]:text-accent-foreground aria-[current=true]:[&_span]:text-inherit',
], {
  variants: {
    variant: {
      default: '[&:not(:disabled,[aria-checked=true],[aria-current=true])]:hover:text-accent-ink',
      destructive: 'text-err-ink enabled:hover:text-err',
      back: 'pl-(--layout-menu-back-inset) text-dialog-hint enabled:hover:text-accent-ink',
    },
    hasAction: { true: 'min-w-0 flex-1 pr-(--layout-hairline)', false: 'w-full' },
  },
  defaultVariants: { variant: 'default', hasAction: false },
});

export const dropdownMenuItemIconVariants = cva('shrink-0', {
  variants: {
    variant: {
      default: 'text-dialog-hint mouse:group-hover/menu-item:text-inherit',
      destructive: 'text-inherit',
      back: null,
    },
  },
  defaultVariants: { variant: 'default' },
});

export const dropdownMenuItemTitleVariants = cva('block min-w-0 truncate face-app type-control-detail emphasis-regular', {
  variants: {
    variant: {
      default: 'text-inherit',
      destructive: 'text-inherit',
      back: null,
    },
    hasNote: { true: null, false: 'flex-1' },
  },
  defaultVariants: { variant: 'default', hasNote: false },
});
