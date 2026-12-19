import { cva } from 'class-variance-authority';

// A 12px icon, 1px padding and a transparent 1px edge fit the shortest text row.
// Only the desktop transcript has room to center the chip in a taller line.
export const inlineChip = cva(
  'box-border inline-flex h-4 max-w-full align-top items-center whitespace-nowrap rounded-md border border-transparent py-(--layout-pixel) face-app type-control-caption emphasis-heading rhythm-chip',
  {
    variants: {
      editing: { false: 'mouse:align-middle' },
      split: { true: '', false: 'gap-(--layout-xs) px-(--layout-fixed-5)' },
      tone: {
        default: 'text-accent-ink',
        goal: 'bg-ok/10 text-ok-ink',
        plan: 'bg-link/10 text-you-message-foreground',
        review: 'bg-machine-purple/10 text-you-message-foreground',
        compact: 'bg-warn-surface text-warn',
        clear: 'bg-err/10 text-err-ink',
      },
    },
    // The request itself uses bg-code, so its chips need a separate fill.
    compoundVariants: [
      { tone: 'default', editing: true, className: 'bg-code' },
      { tone: 'default', editing: false, className: 'bg-accent-surface' },
    ],
    defaultVariants: { editing: false, split: false, tone: 'default' },
  },
);
