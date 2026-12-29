import { Slot } from '@radix-ui/react-slot';
import { forwardRef, useContext, useImperativeHandle, useRef, type HTMLAttributes, type KeyboardEvent, type ReactNode } from 'react';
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
import { useDialogFocus } from './use-dialog-focus';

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
}>(function PopoverContent({ size, role = 'dialog', label, at, asChild, passive = false, className, style, onClick, onKeyDown, ...props }, ref) {
  const popover = useContext(PopoverContext);
  const frame = useRef<HTMLDivElement>(null);
  useImperativeHandle(ref, () => frame.current as HTMLDivElement);
  const isModal = role === 'dialog' && !passive;
  const dialogKey = useDialogFocus(frame, () => popover?.onOpenChange(false),
    onKeyDown as ((event: KeyboardEvent<HTMLElement>) => void) | undefined, isModal && !!popover?.open);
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
      onContextMenu={(event) => {
        if (size !== 'menu' || event.target !== event.currentTarget) return;
        event.stopPropagation();
        event.preventDefault();
        popover.onOpenChange(false);
      }}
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
        tabIndex={isModal ? -1 : undefined}
        {...props}
        ref={frame}
        onKeyDown={isModal ? dialogKey : onKeyDown}
        role={role}
        aria-modal={isModal || undefined}
        aria-label={label}
        className={cn(popoverVariants({ size: at?.width === undefined ? size : 'anchor' }), passive && 'pointer-events-auto', isModal && 'outline-none', className)}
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
