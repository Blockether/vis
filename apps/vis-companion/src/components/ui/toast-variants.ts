import { cva } from 'class-variance-authority';

// Old kind neutral is default, ok is success, warn is warning and err is destructive.
export const toastVariants = cva(
  'pointer-events-auto relative border bg-panel pt-(--layout-xs) pr-(--layout-xs) pb-(--layout-control) pl-(--layout-md) face-app type-control-copy text-dialog-foreground shadow-float [overflow-wrap:anywhere] transition-[opacity,translate] duration-(--vis-panel-duration) starting:-translate-x-2 starting:opacity-0 motion-reduce:transition-none',
  {
    variants: {
      variant: {
        default: 'border-link',
        success: 'border-ok',
        warning: 'border-warn-strong',
        destructive: 'border-err',
      },
    },
    defaultVariants: { variant: 'default' },
  },
);

export const toastTrackVariants = cva('absolute -inset-x-px bottom-0 h-(--vis-toast-meter-size)', {
  variants: {
    variant: {
      default: 'bg-link/30',
      success: 'bg-ok/30',
      warning: 'bg-warn-strong/30',
      destructive: 'bg-err/30',
    },
  },
  defaultVariants: { variant: 'default' },
});

export const toastFillVariants = cva('absolute -inset-x-px bottom-0 h-(--vis-toast-meter-size) origin-left animate-toast-countdown', {
  variants: {
    variant: {
      default: 'bg-link',
      success: 'bg-ok',
      warning: 'bg-warn-strong',
      destructive: 'bg-err',
    },
  },
  defaultVariants: { variant: 'default' },
});
