import { Slot } from '@radix-ui/react-slot';
import { forwardRef, useContext, useRef, type HTMLAttributes, type ReactNode } from 'react';
import { createPortal } from 'react-dom';
import { cn } from '@/lib/utils';
import type { MenuPosition } from '../../lib/anchored-menu';
import { useBackLayer } from '../../lib/edge-back';
import { layoutViewport } from '../../lib/viewport-metrics';
import { useKeyboardInset } from '../../lib/viewport';
import type { PANEL_SIZES } from './menu-sizes';
import { PopoverContext } from './popover-context';
import { popoverPosition } from './popover-position';
import { popoverVariants } from './popover-variants';

export function Popover({ open, onOpenChange, children }: {
  open: boolean;
  onOpenChange: (open: boolean) => void;
  children: ReactNode;
}) {
  return <PopoverContext.Provider value={{ open, onOpenChange }}>{children}</PopoverContext.Provider>;
}

/**
 * Anchor the same panel at all screen widths. The caller sets which part scrolls.
 * Keep the height cap in step with MAX_HEIGHT_FRACTION in the placement code.
 */
export const PopoverContent = forwardRef<HTMLDivElement, HTMLAttributes<HTMLDivElement> & {
  size: keyof typeof PANEL_SIZES;
  label: string;
  /** Use the edge margin until the caller can measure its trigger. */
  at: MenuPosition | null;
  asChild?: boolean;
  /** A peek, e.g. on hover: no scrim, so the page under it keeps its pointer. */
  passive?: boolean;
}>(function PopoverContent({ size, role = 'dialog', label, at, asChild, passive = false, className, style, onClick, ...props }, ref) {
  const popover = useContext(PopoverContext);
  const keyboardInset = useKeyboardInset();
  // Back closes the panel before the screen below it.
  useBackLayer(popover?.open ? () => popover.onOpenChange(false) : null);

  // The click of the touch that opens the panel can land on the new scrim.
  // Dismiss only if the press starts on the scrim.
  const dismissOnClick = useRef(false);
  if (!popover?.open) return null;

  const Content = asChild ? Slot : 'div';
  return createPortal(
    <div
      className={passive ? 'pointer-events-none fixed inset-0 z-50' : 'fixed inset-0 z-50'}
      role="presentation"
      onPointerDown={(event) => {
        dismissOnClick.current = event.target === event.currentTarget;
      }}
      onClick={() => {
        if (dismissOnClick.current) popover.onOpenChange(false);
        dismissOnClick.current = false;
      }}
    >
      <Content
        data-slot="popover-content"
        {...props}
        ref={ref}
        role={role}
        aria-modal={role === 'dialog' && !passive ? true : undefined}
        aria-label={label}
        className={cn(popoverVariants({ size: at?.width === undefined ? size : 'anchor' }), passive && 'pointer-events-auto', className)}
        style={{ ...popoverPosition(at, keyboardInset, layoutViewport().height), ...style }}
        onClick={(event) => {
          event.stopPropagation();
          onClick?.(event);
        }}
      />
    </div>,
    document.body,
  );
});
PopoverContent.displayName = 'PopoverContent';
