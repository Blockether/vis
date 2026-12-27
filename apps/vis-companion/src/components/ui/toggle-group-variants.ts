import { cva } from 'class-variance-authority';

export const toggleGroupVariants = cva('flex max-w-full', {
  variants: {
    variant: {
      default: 'flex-wrap pl-(--layout-pixel) min-w-0 [&>*]:max-w-full',
      segments: 'flex-wrap pl-(--layout-pixel) pt-(--layout-pixel)',
      compact: 'min-w-0 flex-wrap pl-(--layout-pixel) pt-(--layout-pixel)',
    },
  },
});

export const toggleGroupItemVariants = cva(
  'relative items-center justify-center face-app focus-visible:z-[2] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-45',
  {
    variants: {
      variant: {
        compact: '-ml-(--layout-pixel) -mt-(--layout-pixel) inline-flex h-7 min-w-0 max-w-full whitespace-nowrap border px-(--layout-sm) type-control-detail mouse:h-6 focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent-ink',
        default: '-ml-(--layout-pixel) border type-control-detail inline-flex h-8 min-w-0 px-(--layout-control) focus-visible:ring-2 focus-visible:ring-accent-edge mouse:h-7',
        segments: '-ml-(--layout-pixel) border type-control-detail -mt-(--layout-pixel) flex min-h-11 min-w-16 px-(--layout-md) transition-colors duration-150 focus-visible:border-accent-edge focus-visible:ring-1 focus-visible:ring-accent-edge motion-reduce:transition-none mouse:min-h-7',
      },
      pressed: {
        true: 'z-[1] bg-accent text-accent-foreground',
        false: 'bg-input text-white enabled:hover:text-accent-ink',
      },
    },
    compoundVariants: [
      { variant: ['default', 'segments', 'compact'], pressed: true, className: 'border-accent' },
      { variant: ['default', 'segments', 'compact'], pressed: false, className: 'border-field-edge' },
      { variant: 'segments', pressed: false, className: 'enabled:active:bg-hover' },
    ],
  },
);
