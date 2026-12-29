import { cva } from 'class-variance-authority';

// The default size keeps its name. The compact size becomes sm.
export const switchVariants = cva(
  'relative inline-flex shrink-0 items-center rounded-none border-0 switch-track p-(--layout-switch-inset) transition-colors ease-out after:absolute after:inset-x-0 after:inset-y-[-8px] after:content-[""] focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-offset-(--vis-focus-width) focus-visible:outline-accent-edge forced-colors:border disabled:opacity-(--vis-disabled-choice-opacity) motion-reduce:transition-none',
  {
    variants: {
      size: {
        default: '',
        sm: 'switch-small',
      },
      checked: { true: 'bg-accent', false: 'bg-dialog-hint/25' },
    },
    defaultVariants: { size: 'default' },
  },
);

// The track supplies the thumb size and travel distance.
export const switchThumbVariants = cva('size-(--layout-switch-thumb) rounded-none forced-colors:bg-[ButtonText] transition-transform ease-out', {
  variants: {
    checked: { true: 'bg-accent-foreground translate-x-(--layout-switch-thumb)', false: 'translate-x-0 bg-dialog-hint' },
    busy: { true: 'animate-pulse motion-reduce:animate-none' },
  },
});
