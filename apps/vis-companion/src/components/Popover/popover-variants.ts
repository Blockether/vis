import { cva } from 'class-variance-authority';
import { PANEL_SIZES } from '@/lib/ui/menu-sizes';

// Keep the menu and browse widths. Use the field width for a framed panel.
export const popoverVariants = cva(
  [
    'absolute bottom-[var(--menu-bottom,auto)] left-[var(--menu-left)] top-[var(--menu-top,auto)] flex flex-col overflow-hidden border border-dialog-edge bg-panel shadow-float',
    'popover-frame max-w-[calc(100vw-24px)] max-h-[min(var(--menu-max-height,70dvh),calc(100dvh-var(--menu-keyboard,0px)-24px))]',
    'transition-[opacity,transform,translate,scale,rotate] starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none',
  ],
  {
    variants: {
      size: {
        menu: PANEL_SIZES.menu.className,
        browse: PANEL_SIZES.browse.className,
        rows: PANEL_SIZES.rows.className,
        anchor: 'w-[var(--menu-width)]',
      },
    },
  },
);
