import { cva } from 'class-variance-authority';

/**
 * A popup that a person keeps in sight while the page behind it stays usable. A phone has
 * no room for a second window, so the popup is the pane there; a desk gets a window that
 * the person drags by its bar and resizes at its corner.
 */
export const floatingWindowVariants = cva('flex min-h-0 flex-col bg-panel', {
  variants: {
    mode: {
      pane: 'inset-0 border-0',
      float: 'border border-edge-strong shadow-float',
    },
  },
  defaultVariants: { mode: 'pane' },
});

export const floatingWindowBarVariants = cva(
  'flex min-h-(--layout-window-bar) shrink-0 touch-none select-none items-stretch border-b border-edge-strong bg-panel-2 text-dialog-foreground outline-none mouse:min-h-(--layout-window-bar)',
  {
    variants: {
      mode: {
        pane: null,
        float: 'cursor-grab active:cursor-grabbing',
      },
    },
    defaultVariants: { mode: 'pane' },
  },
);
