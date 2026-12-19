import { Slot } from '@radix-ui/react-slot';
import type { VariantProps } from 'class-variance-authority';
import {
  createContext,
  forwardRef,
  useContext,
  useId,
  useImperativeHandle,
  useLayoutEffect,
  useRef,
  type ComponentPropsWithoutRef,
  type KeyboardEvent,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { cn } from '@/lib/utils';
import { useEdgeBack } from '../../lib/edge-back';
import { dialogHeaderVariants, dialogVariants } from './dialog-variants';
import { CloseButton } from '@/components/ui/button';
import { closeWith, overlayLayer, sessionLayer } from './layers';
import { LIST_EDGE } from './text';
import { CompactText } from './text-context';

// A sheet that starts below the top edge has no notch above its header.
const IsContentSheet = createContext(false);
// A screen covers the whole window, so its frame draws no border or shadow.
const IsScreen = createContext(false);

type DialogLayerProps = ComponentPropsWithoutRef<'div'> & {
  onOpenChange: (open: boolean) => void;
  /**
   * Full and split use the full phone height. Fit and wide stop at their content.
   * On a desktop, fit keeps its content height. The others have a fixed height
   * so new content does not resize the dialog. Wide and split give two columns more room.
   * Screen fills the whole window on a desktop too.
   */
  variant?: NonNullable<VariantProps<typeof dialogVariants>['variant']>;
  /** Use the session pane to keep the session list and header available. */
  within?: 'app' | 'session';
  paneClassName?: string;
};

type DialogProps = DialogLayerProps & {
  /** A caller that mounts the dialog when needed can omit this prop. */
  open?: boolean;
};

export const Dialog = forwardRef<HTMLDivElement, DialogProps>(
  function Dialog({ open = true, ...props }, ref) {
    return open ? <DialogLayer {...props} ref={ref} /> : null;
  },
);
Dialog.displayName = 'Dialog';

const DialogLayer = forwardRef<HTMLDivElement, DialogLayerProps>(function DialogLayer({
  onOpenChange,
  variant = 'full',
  within = 'app',
  children,
  className,
  paneClassName,
  onPointerDown,
  onClick,
  ...props
}, ref) {
  const { host: portalHost, position } = within === 'session' ? sessionLayer() : overlayLayer();
  const dismissOnClick = useRef(false);
  const dismiss = () => onOpenChange(false);
  // A swipe from the left edge moves the top layer with the finger and then dismisses it.
  // The pane below is already visible as the dialog moves.
  const { pane: edgeBack } = useEdgeBack(dismiss, { isLayer: true });
  const stopsAtContent = variant === 'fit' || variant === 'wide';
  // The session pane already bounds the layer. Give a full run the whole pane.
  const fillsPane = within === 'session' && !stopsAtContent;

  // A short sheet rises from the bottom and its height stops below the notch.
  // The keyboard pins the shell, so the sheet follows it without spare padding.
  // Keep the layer clear. A backdrop filter made open pickers flicker as the transcript changed.
  return createPortal(
    <div
      role="presentation"
      {...props}
      ref={ref}
      data-slot="dialog"
      data-screen={variant === 'screen' || undefined}
      className={cn(
        position,
        'inset-0 z-50 flex justify-center transition-opacity duration-200 starting:opacity-0 motion-reduce:transition-none sm:items-center sm:pb-(--layout-safe-bottom-lg) sm:pl-(--layout-safe-left-lg) sm:pr-(--layout-safe-right-lg) sm:pt-(--layout-safe-top-lg)',
        stopsAtContent ? 'items-end' : 'items-stretch',
        variant === 'screen' && 'sm:p-0',
        className,
      )}
      onPointerDown={(event) => {
        onPointerDown?.(event);
        dismissOnClick.current = !event.defaultPrevented && event.target === event.currentTarget;
      }}
      onClick={(event) => {
        onClick?.(event);
        if (!event.defaultPrevented && dismissOnClick.current && event.target === event.currentTarget) dismiss();
        dismissOnClick.current = false;
      }}
    >
      <div
        ref={edgeBack}
        className={cn(dialogVariants({ variant: fillsPane ? null : variant, fillsPane }), paneClassName)}
        role="presentation"
        onClick={(event) => event.stopPropagation()}
      >
        <IsScreen.Provider value={variant === 'screen'}>
          <IsContentSheet.Provider value={stopsAtContent}>{children}</IsContentSheet.Provider>
        </IsScreen.Provider>
      </div>
    </div>,
    portalHost,
  );
});
DialogLayer.displayName = 'DialogLayer';

type DialogPaneHeaderProps = Omit<ComponentPropsWithoutRef<'header'>, 'title' | 'onClose'> & {
  title: ReactNode;
  subtitle?: ReactNode;
  /** A Back control before the name. */
  leading?: ReactNode;
  /** The header draws BandButton cells as 28px squares. */
  actions?: ReactNode;
  wrapActions?: boolean;
  onClose?: () => void;
  closeLabel?: string;
};

// Use a light row with a name chip beside the chat. Match the session header height
// so the close button aligns with the controls beside it.
export const DialogPaneHeader = forwardRef<HTMLElement, DialogPaneHeaderProps>(function DialogPaneHeader({
  title,
  subtitle,
  leading,
  actions,
  wrapActions = false,
  onClose,
  closeLabel,
  className,
  ...props
}, ref) {
  return (
    <header
      role="presentation"
      {...props}
      ref={ref}
      data-slot="dialog-pane-header"
      className={cn('pane-header flex shrink-0 items-center gap-(--layout-xs) px-(--layout-sm) text-fg', wrapActions ? 'app-header-wrap min-h-13' : 'h-13', className)}
    >
      {leading}
      <DialogTitle className="pane-header-title flex h-6 min-w-0 shrink items-center bg-hover px-(--layout-sm) type-pane-title rhythm-row emphasis-label">
        <span className={wrapActions ? '[overflow-wrap:anywhere]' : 'truncate'}>{title}</span>
      </DialogTitle>
      {subtitle && (
        <div className="pane-header-title min-w-0 truncate px-(--layout-xs) type-pane-title rhythm-row text-dialog-hint">{subtitle}</div>
      )}
      <span className="flex-1" />
      {actions}
      {onClose && closeLabel && <CloseButton aria-label={closeLabel} onClick={onClose} />}
    </header>
  );
});
DialogPaneHeader.displayName = 'DialogPaneHeader';

type DialogHeaderProps = Omit<ComponentPropsWithoutRef<'header'>, 'title' | 'onClose'> & {
  title: ReactNode;
  /** Use this ID when the surface uses aria-labelledby. */
  titleId?: string;
  subtitle?: ReactNode;
  subtitleId?: string;
  wrapActions?: boolean;
  /** Keep the heading accessible when the subtitle stands alone. */
  isTitleHidden?: boolean;
  /** Keep a file name on one line. The full title stays accessible. */
  isTitleTruncated?: boolean;
  /** BandButton cells put actions by the title, close to the content they affect. */
  actions?: ReactNode;
  /** Keep the close button below the safe-area inset. */
  isUnderNotch?: boolean;
  /** Draw a thin line between this band and the band below it. */
  isStacked?: boolean;
  /** Put Back before a file name to keep it clear of the Share action. */
  isCloseLeading?: boolean;
  /** Match the app bar, clear the macOS window controls and let the reader drag the window. */
  isWindowTop?: boolean;
  /** A BandButton cell before the title, such as Back to the chat. */
  leading?: ReactNode;
  /** Controls in place of the visible title, on the panel paper. The title stays for screen readers. */
  band?: ReactNode;
} & (
  | { onClose: () => void; closeLabel: string }
  | { onClose?: undefined; closeLabel?: undefined }
);

// Align the title at the start to make room for a subtitle. Match the list band height
// and keep a full-width edge where the scrolling body meets the header.
export const DialogHeader = forwardRef<HTMLElement, DialogHeaderProps>(function DialogHeader({
  title,
  titleId,
  subtitle,
  subtitleId,
  wrapActions = false,
  isTitleHidden = false,
  isTitleTruncated = false,
  actions,
  closeLabel,
  onClose,
  isUnderNotch = false,
  isStacked = false,
  isCloseLeading = false,
  isWindowTop = false,
  leading,
  band,
  className,
  ...props
}, ref) {
  const height = useContext(IsScreen) ? 'screen' : band ? 'band' : 'default';
  const close = onClose
    ? <CloseButton className="w-9" size={isCloseLeading ? 'band-leading' : 'band'} aria-label={closeLabel} onClick={onClose} />
    : null;
  return (
    <header
      role="presentation"
      {...props}
      ref={ref}
      data-slot="dialog-header"
      data-tauri-drag-region={isWindowTop || undefined}
      className={cn(
        dialogHeaderVariants({ isUnderNotch, isWindowTop, isStacked, wrapActions, height }),
        className,
      )}
    >
      {isCloseLeading && close}
      {leading}
      <div data-tauri-drag-region={isWindowTop || undefined} className={cn('min-w-0 flex-1 self-center py-(--layout-xs)', !isCloseLeading && LIST_EDGE, band && 'flex items-center text-foreground')}>
        {/* File names use one row. Questions can wrap to three. */}
        <DialogTitle
          id={titleId}
          className={isTitleHidden || band
            ? 'sr-only'
            : cn('face-app type-control-detail emphasis-label spacing-default text-foreground', isTitleTruncated ? 'truncate' : 'line-clamp-3')}
          title={typeof title === 'string' ? title : undefined}
        >
          {title}
        </DialogTitle>
        {band}
        {subtitle && (
          <DialogDescription id={subtitleId} className="truncate">
            {subtitle}
          </DialogDescription>
        )}
      </div>
      {actions}
      {!isCloseLeading && close}
    </header>
  );
});
DialogHeader.displayName = 'DialogHeader';

export const DialogTitle = forwardRef<HTMLHeadingElement, ComponentPropsWithoutRef<'h2'> & { asChild?: boolean }>(
  function DialogTitle({ asChild = false, ...props }, ref) {
    const Component = asChild ? Slot : 'h2';
    return <Component {...props} ref={ref} data-slot="dialog-title" />;
  },
);
DialogTitle.displayName = 'DialogTitle';

export const DialogDescription = forwardRef<HTMLParagraphElement, ComponentPropsWithoutRef<'p'> & { asChild?: boolean }>(
  function DialogDescription({ asChild = false, className, ...props }, ref) {
    const Component = asChild ? Slot : 'p';
    const isCompact = useContext(CompactText);
    return (
      <Component
        {...props}
        ref={ref}
        data-slot="dialog-description"
        className={cn('face-app casing-original spacing-default', isCompact ? 'type-control-caption' : 'type-control-detail', 'emphasis-regular text-inherit', className)}
      />
    );
  },
);
DialogDescription.displayName = 'DialogDescription';

type DialogContentProps = Omit<ComponentPropsWithoutRef<'section'>, 'onClose'> & {
  title: string;
  subtitle?: ReactNode;
  describeWithSubtitle?: boolean;
  wrapActions?: boolean;
  isTitleHidden?: boolean;
  /** BandButton cells that act on the body. */
  actions?: ReactNode;
  leading?: ReactNode;
  /** Controls in place of the visible title, such as a search that opens from its icon. */
  band?: ReactNode;
  footer?: ReactNode;
  onClose?: () => void;
  /** Name the close action when it does more than close, such as cancel a request. */
  closeLabel?: string;
  /** Keep Tab and Escape in the dialog and return focus to the opener on close. */
  manageFocus?: boolean;
};

export const DialogContent = forwardRef<HTMLElement, DialogContentProps>(function DialogContent({
  title,
  subtitle,
  describeWithSubtitle = false,
  wrapActions = false,
  isTitleHidden = false,
  actions,
  leading,
  band,
  children,
  footer,
  onClose,
  closeLabel,
  manageFocus = false,
  className,
  onKeyDown,
  ...props
}, ref) {
  const frame = useRef<HTMLElement>(null);
  useImperativeHandle(ref, () => frame.current as HTMLElement, []);
  const subtitleId = useId();
  const description = describeWithSubtitle && subtitle ? subtitleId : undefined;
  const dialogKey = useDialogFocus(frame, onClose, onKeyDown, manageFocus);

  const isContentSheet = useContext(IsContentSheet);
  const isScreen = useContext(IsScreen);
  return (
    <section
      role="dialog"
      aria-modal="true"
      aria-label={title}
      aria-describedby={description}
      tabIndex={manageFocus ? -1 : undefined}
      {...props}
      ref={frame}
      data-slot="dialog-content"
      onKeyDown={manageFocus ? dialogKey : onKeyDown}
      className={cn(
        'flex min-h-0 flex-1 flex-col overflow-hidden rounded-none border-t border-accent bg-panel',
        !isContentSheet && 'pt-(--layout-safe-top)',
        'pb-(--layout-safe-bottom) transition-[opacity,transform,translate,scale,rotate] duration-300 ease-[cubic-bezier(0.22,0.61,0.36,1)] starting:translate-y-full starting:opacity-0 motion-reduce:transition-none sm:border sm:border-dialog-edge sm:pt-0 sm:pb-0 sm:shadow-float sm:duration-200 sm:starting:translate-y-2',
        isScreen && 'sm:border-0 sm:shadow-none',
        manageFocus && 'outline-none',
        wrapActions && 'app-header-container',
        className,
      )}
    >
      <DialogHeader
        title={title}
        leading={leading}
        band={band}
        subtitle={subtitle}
        subtitleId={description}
        wrapActions={wrapActions}
        isTitleHidden={isTitleHidden}
        isWindowTop={isScreen}
        actions={actions}
        {...closeWith(onClose, closeLabel ?? `Close ${title}`)}
      />
      {/* A flex column lets the body scroll and keeps the footer actions in view. */}
      <div className={cn('flex min-h-0 flex-1 flex-col overflow-y-auto overscroll-contain', !isScreen && 'border-t border-edge-strong')}>
        {children}
      </div>
      {footer && (
        <footer className="shrink-0 border-t border-edge-strong bg-panel-2 px-(--layout-gutter) py-(--layout-sm) face-app type-control-caption text-dialog-hint">
          {footer}
        </footer>
      )}
    </section>
  );
});
DialogContent.displayName = 'DialogContent';

/** Shared keyboard boundary for framed dialogs and compact editors. */
export function useDialogFocus(
  frame: React.RefObject<HTMLElement | null>,
  onClose: DialogContentProps['onClose'],
  onKeyDown?: DialogContentProps['onKeyDown'],
  manageFocus = true,
) {
  useLayoutEffect(() => {
    if (!manageFocus) return;
    const node = frame.current;
    if (!node) return;
    const opener = node.ownerDocument.activeElement;
    if (!node.contains(opener)) node.focus({ preventScroll: true });
    return () => {
      if (opener instanceof HTMLElement && opener.isConnected && !node.contains(opener)) {
        opener.focus({ preventScroll: true });
      }
    };
  }, [manageFocus]);

  return (event: KeyboardEvent<HTMLElement>) => {
    if (event.defaultPrevented || event.nativeEvent.isComposing) return;
    const dialog = event.currentTarget;
    if (!dialog.contains(event.target as Node)) return;
    onKeyDown?.(event);
    if (event.defaultPrevented) return;
    if (event.key === 'Escape' && onClose) {
      event.preventDefault();
      event.stopPropagation();
      onClose();
    } else if (event.key === 'Tab') {
      const tabs = [...dialog.querySelectorAll<HTMLElement>(
        'button, input, select, textarea, a[href], [tabindex], [contenteditable="true"]',
      )].filter((node) => node.tabIndex >= 0 && !node.matches(':disabled') && node.getClientRects().length !== 0);
      const index = tabs.indexOf(event.target as HTMLElement);
      if (!tabs.length || index === -1 || (event.shiftKey ? index === 0 : index === tabs.length - 1)) {
        event.preventDefault();
        (event.shiftKey ? tabs.at(-1) : tabs[0])?.focus();
      }
    }
  };
}
