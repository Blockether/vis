import { cva } from 'class-variance-authority';

export const segmentFrame = 'flex shrink-0 divide-x divide-field-edge overflow-hidden border border-field-edge';

export const toggleGroupVariants = cva('flex max-w-full', {
  variants: {
    variant: {
      default: 'flex-wrap pl-(--layout-pixel) min-w-0 [&>*]:max-w-full',
      segments: 'flex-wrap pl-(--layout-pixel) pt-(--layout-pixel)',
      compact: [segmentFrame, 'h-6 mouse:h-5'],
    },
  },
});

export const toggleGroupItemVariants = cva(
  'relative items-center justify-center face-app focus-visible:z-[2] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-45',
  {
    variants: {
      variant: {
        compact: 'inline-flex whitespace-nowrap px-(--layout-sm) type-control-badge focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent-ink',
        default: '-ml-(--layout-pixel) border type-control-detail inline-flex h-8 min-w-0 px-(--layout-control) focus-visible:ring-2 focus-visible:ring-accent-edge mouse:h-7',
        segments: '-ml-(--layout-pixel) border type-control-detail -mt-(--layout-pixel) flex min-h-11 min-w-16 px-(--layout-md) transition-colors duration-150 focus-visible:border-accent-edge focus-visible:ring-1 focus-visible:ring-accent-edge motion-reduce:transition-none mouse:min-h-7',
      },
      pressed: {
        true: 'z-[1] bg-accent text-accent-foreground',
        false: 'bg-input text-white enabled:hover:text-accent-ink',
      },
    },
    compoundVariants: [
      { variant: ['default', 'segments'], pressed: true, className: 'border-accent' },
      { variant: ['default', 'segments'], pressed: false, className: 'border-field-edge' },
      { variant: 'segments', pressed: false, className: 'enabled:active:bg-hover' },
    ],
  },
);
