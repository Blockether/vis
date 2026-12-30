import { cva } from 'class-variance-authority';
import { textControlWidth } from './classes';

// Chip uses the outline variant and default size. The pressed state adds the amber fill.
export const toggleVariants = cva(
  'relative inline-flex shrink-0 items-center justify-center gap-(--layout-compact) border px-(--layout-sm) face-app emphasis-strong transition-colors after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-accent-edge disabled:opacity-(--vis-disabled-muted-opacity) motion-reduce:transition-none mouse:after:content-none',
  {
    variants: {
      variant: { outline: '' },
      size: { default: [textControlWidth, 'min-h-(--layout-control-height) type-compact-control mouse:min-h-(--layout-control-height)'] },
      pressed: {
        true: 'border-accent bg-accent text-accent-foreground',
        false: 'border-field-edge bg-transparent text-dialog-hint enabled:hover:text-white',
      },
    },
    defaultVariants: { variant: 'outline', size: 'default' },
  },
);
