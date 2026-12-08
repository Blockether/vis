import { cva } from 'class-variance-authority';

// ToggleGroup uses default. ChoiceSegments uses segments.
export const toggleGroupVariants = cva('flex max-w-full flex-wrap pl-px', {
  variants: {
    variant: {
      default: 'min-w-0 [&>*]:max-w-full',
      segments: 'pt-px',
    },
  },
});

export const toggleGroupItemVariants = cva(
  'relative -ml-px items-center justify-center border font-mono text-ui focus-visible:z-[2] focus-visible:outline-none disabled:opacity-45',
  {
    variants: {
      variant: {
        default: 'inline-flex h-8 min-w-0 rounded-none px-2.5 focus-visible:ring-2 focus-visible:ring-accent/60 mouse:h-7',
        segments: '-mt-px flex min-h-11 min-w-16 px-3 transition-colors duration-150 focus-visible:border-accent focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed motion-reduce:transition-none mouse:min-h-7',
      },
      pressed: {
        true: 'z-[1] border-accent bg-accent text-accent-foreground',
        false: 'border-field-edge bg-input text-white enabled:hover:text-accent-ink',
      },
    },
    compoundVariants: [
      { variant: 'segments', pressed: false, className: 'enabled:active:bg-hover' },
    ],
  },
);
