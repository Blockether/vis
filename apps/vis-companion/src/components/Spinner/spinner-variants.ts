import { cva } from 'class-variance-authority';

// Tone → variant. Inherit uses the text ink, and accent reports work in progress.
export const spinnerVariants = cva('inline-grid', {
  variants: {
    variant: { inherit: '', accent: 'text-accent-ink' },
  },
  defaultVariants: { variant: 'inherit' },
});
