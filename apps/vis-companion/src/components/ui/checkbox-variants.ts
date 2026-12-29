import { cva } from 'class-variance-authority';

// The row and bare variants keep their names and frames.
export const checkboxVariants = cva(
  'relative flex min-h-(--layout-choice-height) min-w-0 items-center gap-(--layout-gap) border text-left face-app type-control-detail transition-colors focus-visible:z-[2] focus-visible:border-accent-edge focus-visible:outline-none focus-visible:ring-(length:--vis-focus-thin-width) focus-visible:ring-accent-edge disabled:text-muted motion-reduce:transition-none mouse:min-h-(--layout-choice-height)',
  {
    variants: {
      variant: {
        row: 'w-full px-(--layout-control) py-(--layout-xs)',
        icon: 'w-8 shrink-0 justify-center self-center border-transparent mouse:w-7',
        bare: '-ml-(--layout-pixel) w-fit max-w-full border-transparent py-(--layout-xs) text-white enabled:hover:text-accent-ink',
      },
      checked: { true: '', false: '' },
    },
    compoundVariants: [
      { variant: 'row', checked: true, class: 'z-[1] border-accent bg-hover text-accent-ink' },
      { variant: 'row', checked: false, class: 'border-field-edge bg-input text-white enabled:hover:text-accent-ink enabled:active:bg-hover' },
    ],
    defaultVariants: { variant: 'row' },
  },
);
