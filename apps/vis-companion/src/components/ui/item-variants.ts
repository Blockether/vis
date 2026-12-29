import { cva } from 'class-variance-authority';

// ListRow: unframed uses default, framed uses outline. Regular uses default, compact uses sm.
export const itemVariants = cva(
  'flex w-full min-w-0 items-center gap-(--layout-gap) text-left transition-colors enabled:hover:text-accent-ink enabled:active:bg-hover focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-(--vis-disabled-item-opacity) motion-reduce:transition-none',
  {
    variants: {
      variant: { default: '', outline: 'border' },
      size: {
        default: 'min-h-(--layout-item) py-(--layout-sm)',
        sm: 'relative min-h-(--layout-item-small) py-(--layout-hairline) after:absolute after:inset-x-0 after:-inset-y-1 after:content-[""] mouse:min-h-(--layout-item-small) mouse:py-0 mouse:after:content-none',
      },
      inset: { regular: 'px-(--layout-gutter)', 'live-view': 'px-(--layout-live-inset)' },
      selected: { true: 'bg-panel-2', false: '' },
    },
    compoundVariants: [
      { variant: 'outline', selected: true, className: 'border-accent' },
      { variant: 'outline', selected: false, className: 'border-edge-strong bg-panel' },
    ],
    defaultVariants: { variant: 'default', size: 'default', inset: 'regular', selected: false },
  },
);

// ChoiceRow keeps its row, card and bare variants.
export const itemChoiceVariants = cva(
  'relative flex min-h-(--layout-choice-height) min-w-0 items-center gap-(--layout-gap) border text-left face-app type-control-detail transition-colors focus-visible:z-[2] focus-visible:border-accent-edge focus-visible:outline-none focus-visible:ring-(length:--vis-focus-thin-width) focus-visible:ring-accent-edge disabled:text-muted motion-reduce:transition-none mouse:min-h-(--layout-choice-height)',
  {
    variants: {
      variant: {
        row: 'w-full px-(--layout-control) py-(--layout-xs)',
        card: 'w-full px-(--layout-md) py-(--layout-control)',
        bare: '-ml-(--layout-pixel) w-fit max-w-full border-transparent py-(--layout-xs) text-white enabled:hover:text-accent-ink',
      },
      checked: { true: '', false: '' },
    },
    compoundVariants: [
      { variant: ['row', 'card'], checked: true, className: 'z-[1] border-accent bg-hover text-accent-ink' },
      { variant: ['row', 'card'], checked: false, className: 'border-field-edge bg-input text-white enabled:hover:text-accent-ink enabled:active:bg-hover' },
    ],
    defaultVariants: { variant: 'row' },
  },
);

// OptionRow: a row inset in its list; the keyboard option gets a quiet fill. A mouse gets a dense row; touch keeps 36px.
export const itemOptionVariants = cva(
  'grid min-h-(--layout-option) w-full gap-(--layout-md) px-(--layout-control) py-(--layout-compact) mouse:min-h-(--layout-option) mouse:py-(--layout-hairline) text-left transition-colors motion-reduce:transition-none',
  {
    variants: {
      selected: {
        true: 'bg-hover text-dialog-foreground',
        false: 'text-dialog-foreground enabled:hover:bg-hover/60',
      },
    },
  },
);

// ChoiceCell keeps its cell and list variants. Both use the same selected fill.
export const itemChoiceCellFill = cva('', {
  variants: {
    variant: { cell: '', list: '' },
    selected: {
      true: 'bg-accent text-accent-foreground',
      false: 'text-white enabled:hover:text-accent-ink',
    },
  },
  compoundVariants: [
    { variant: 'cell', selected: false, className: 'bg-input' },
    { variant: 'list', selected: false, className: 'bg-panel' },
  ],
});
