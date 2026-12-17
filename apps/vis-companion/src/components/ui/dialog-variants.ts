import { cva } from 'class-variance-authority';

const desktopHeight = 'sm:h-[min(38rem,100%)]';
const phoneCeiling = 'max-h-[calc(100%-env(safe-area-inset-top))]';
const wide = 'sm:max-w-4xl mouse:max-w-6xl';

// Old size full, fit, wide and split keep their names as variants.
export const dialogVariants = cva('flex w-full flex-col', {
  variants: {
    variant: {
      full: ['sm:max-w-xl', desktopHeight],
      fit: ['sm:max-w-xl', phoneCeiling, 'sm:h-auto'],
      wide: [wide, phoneCeiling, desktopHeight],
      split: [wide, desktopHeight],
      // The whole window: no margin, frame or shadow, for a screen with its own navigation.
      screen: 'sm:max-w-none sm:h-full',
    },
    fillsPane: {
      true: 'sm:max-w-none sm:h-full',
      false: null,
    },
  },
  defaultVariants: { variant: 'full' },
});

export const dialogHeaderVariants = cva(
  'flex min-h-12 shrink-0 items-stretch overflow-hidden bg-dialog-title text-dialog-title-foreground mouse:min-h-9',
  {
    variants: {
      isUnderNotch: { true: 'box-content pt-[env(safe-area-inset-top)] sm:pt-0' },
      isWindowTop: { true: 'titlebar:min-h-12 titlebar:pl-20' },
      isStacked: { true: 'border-t border-dialog-title-foreground/20' },
      wrapActions: { true: 'app-header-wrap' },
    },
  },
);
