import { cva } from 'class-variance-authority';

export const itemInsets = {
  regular: 'px-(--layout-gutter)',
  'live-view': 'px-(--layout-live-inset)',
  md: 'px-(--layout-md)',
  sm: 'px-(--layout-sm)',
};

// ListRow: unframed uses default, framed uses outline. Regular uses default, compact uses sm.
export const itemVariants = cva(
  'flex w-full min-w-0 items-center gap-(--layout-gap) text-left transition-colors enabled:hover:text-accent-ink enabled:active:bg-hover focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-(--disabled-item-opacity) motion-reduce:transition-none',
  {
    variants: {
      variant: { default: '', outline: 'border' },
      size: {
        default: 'min-h-(--layout-item) py-(--layout-xs)',
        sm: 'relative min-h-(--layout-item-small) py-(--layout-hairline) after:absolute after:inset-x-0 after:-inset-y-1 after:content-[""] mouse:min-h-(--layout-item-small) mouse:py-0 mouse:after:content-none',
      },
      inset: itemInsets,
      selected: { true: 'bg-panel-2', false: '' },
    },
    compoundVariants: [
      { variant: 'outline', selected: true, className: 'border-accent' },
      { variant: 'outline', selected: false, className: 'border-edge-strong bg-panel' },
    ],
    defaultVariants: { variant: 'default', size: 'default', inset: 'regular', selected: false },
  },
);

export const itemChoiceVariants = cva(
  'relative flex min-h-(--layout-choice-height) min-w-0 items-center gap-(--layout-gap) border text-left face-app type-ui transition-colors focus-visible:z-[2] focus-visible:border-accent-edge focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-accent-edge disabled:text-muted motion-reduce:transition-none mouse:min-h-(--layout-choice-height) w-full px-(--layout-control) py-(--layout-xs)',
  {
    variants: {
      checked: {
        true: 'z-[1] border-accent bg-hover text-accent-ink',
        false: 'border-field-edge bg-input text-white enabled:hover:text-accent-ink enabled:active:bg-hover',
      },
    },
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
