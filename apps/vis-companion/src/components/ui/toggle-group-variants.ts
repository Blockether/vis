import { cva } from 'class-variance-authority';

export const segmentFrame = 'flex shrink-0 divide-x divide-field-edge rounded-none border border-field-edge';

export const toggleGroupVariants = cva('flex max-w-full', {
  variants: {
    variant: {
      default: 'flex-wrap pl-px min-w-0 [&>*]:max-w-full',
      segments: 'flex-wrap pl-px pt-px',
      compact: [segmentFrame, 'h-6 mouse:h-5'],
    },
  },
});

export const toggleGroupItemVariants = cva(
  'relative items-center justify-center font-mono focus-visible:z-[2] focus-visible:outline-none disabled:opacity-45',
  {
    variants: {
      variant: {
        compact: 'inline-flex whitespace-nowrap px-2 text-chip focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent-ink',
        default: '-ml-px border text-ui inline-flex h-8 min-w-0 rounded-none px-2.5 focus-visible:ring-2 focus-visible:ring-accent/60 mouse:h-7',
        segments: '-ml-px border text-ui -mt-px flex min-h-11 min-w-16 px-3 transition-colors duration-150 focus-visible:border-accent focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed motion-reduce:transition-none mouse:min-h-7',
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
