import { cva } from 'class-variance-authority';

// Old kind neutral is default, ok is success, warn is warning and err is destructive.
export const alertVariants = cva('border font-mono text-body [overflow-wrap:anywhere]', {
  variants: {
    variant: {
      default: 'border-edge-strong bg-level-project text-footer-strong',
      success: 'border-ok/50 bg-ok/10 text-footer-strong',
      warning: 'border-warn-strong/60 bg-warn-surface text-warn',
      destructive: 'border-err/50 bg-err/10 text-err',
    },
  },
  defaultVariants: { variant: 'default' },
});
