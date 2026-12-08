import { cva } from 'class-variance-authority';

// KeyCap → Kbd. Chip and text keep their sizes. isLit → lit.
export const kbdVariants = cva('shrink-0 whitespace-nowrap font-mono font-bold normal-case tracking-normal', {
  variants: {
    size: { chip: 'text-chip', text: '' },
    lit: { true: 'text-accent-ink', false: 'text-dialog-foreground' },
    pointerOnly: { true: 'hidden mouse:inline', false: 'inline' },
  },
  defaultVariants: { size: 'chip', lit: false, pointerOnly: false },
});
