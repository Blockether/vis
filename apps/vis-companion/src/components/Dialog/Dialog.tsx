import { useDialogFocus } from '@/lib/ui/use-dialog-focus';
import { Slot } from '@radix-ui/react-slot';
import type { VariantProps } from 'class-variance-authority';
import {
  createContext,
  forwardRef,
  useContext,
  useId,
  useImperativeHandle,
  useRef,
  type ComponentPropsWithoutRef,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { cn } from '@/lib/utils';
import { useEdgeBack } from '@/lib/edge-back';
import { dialogHeaderVariants, dialogVariants } from './dialog-variants';
import { Button } from '@/components/Button/Button';
import { closeWith, overlayLayer, sessionLayer } from '@/lib/ui/layers';
import { LIST_EDGE } from '@/components/Text/Text';
import { CompactText } from '@/components/Text/text-context';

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
        'inset-0 z-50 flex justify-center transition-opacity duration-(--panel-duration) starting:opacity-0 motion-reduce:transition-none sm:items-center sm:pb-(--layout-safe-bottom-lg) sm:pl-(--layout-safe-left-lg) sm:pr-(--layout-safe-right-lg) sm:pt-(--layout-safe-top-lg)',
        stopsAtContent ? 'items-end' : 'items-stretch',
        variant === 'screen' && 'sm:pt-0 sm:pr-(--layout-safe-right) sm:pb-0 sm:pl-(--layout-safe-left)',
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
      className={cn('pane-header edge-start edge-end flex shrink-0 items-center icon-row text-fg', wrapActions ? 'app-header-wrap min-h-(--height-lg)' : 'h-(--height-lg)', className)}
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
      {onClose && closeLabel && <Button variant="close" aria-label={closeLabel} onClick={onClose} />}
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
  /** A full screen that opens over a session: Back comes first and the row matches the session header. */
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
function headerHeight(isPaneTall: boolean, band: ReactNode) {
  if (isPaneTall) return 'screen';
  return band ? 'band' : 'default';
}

type HeaderHeadingProps = Pick<DialogHeaderProps, 'title' | 'titleId' | 'subtitle' | 'subtitleId' | 'isTitleHidden'
  | 'isTitleTruncated' | 'isCloseLeading' | 'isWindowTop' | 'band'>;

function headingInset({ isCloseLeading, subtitle }: HeaderHeadingProps) {
  if (!isCloseLeading) return LIST_EDGE;
  return subtitle ? 'px-(--layout-md)' : 'px-(--layout-md) mouse:py-0';
}

function titleClass({ isTitleHidden, band, isCloseLeading, isTitleTruncated }: HeaderHeadingProps) {
  if (isTitleHidden || band) return 'sr-only';
  return cn(
    isCloseLeading
      ? 'type-navigation-copy emphasis-heading text-white'
      : 'face-app type-ui emphasis-label spacing-default text-foreground',
    // File names use one row. Questions can wrap to three.
    isTitleTruncated ? 'truncate' : 'line-clamp-3',
  );
}

function HeaderHeading(props: HeaderHeadingProps) {
  const { title, titleId, subtitle, subtitleId, isWindowTop, band } = props;
  return (
    <div data-tauri-drag-region={isWindowTop || undefined}
      className={cn('min-w-0 flex-1 self-center py-(--layout-xs)', headingInset(props), band && 'flex items-center text-foreground')}>
      <DialogTitle id={titleId} className={titleClass(props)} title={typeof title === 'string' ? title : undefined}>
        {title}
      </DialogTitle>
      {band}
      {subtitle && (
        <DialogDescription id={subtitleId} className="truncate">
          {subtitle}
        </DialogDescription>
      )}
    </div>
  );
}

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
  isCloseLeading = false,
  isWindowTop = false,
  leading,
  band,
  className,
  ...props
}, ref) {
  const height = headerHeight(useContext(IsScreen) || isCloseLeading, band);
  const close = onClose
    ? <Button variant="close" className={isCloseLeading ? undefined : 'w-9 max-sm:w-11'} size={isCloseLeading ? 'band-leading' : 'band'} aria-label={closeLabel} onClick={onClose} />
    : null;
  return (
    <header
      role="presentation"
      {...props}
      ref={ref}
      data-slot="dialog-header"
      data-tauri-drag-region={isWindowTop || undefined}
      className={cn(
        dialogHeaderVariants({ isUnderNotch, isWindowTop, wrapActions, height }),
        className,
      )}
    >
      {isCloseLeading && close}
      {leading}
      <HeaderHeading {...{ title, titleId, subtitle, subtitleId, isTitleHidden, isTitleTruncated, isCloseLeading, isWindowTop, band }} />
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
        className={cn('face-app casing-original spacing-default', isCompact ? 'type-control-caption' : 'type-ui', 'emphasis-regular text-inherit', className)}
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
  /** Every dialog keeps Tab inside and returns focus to its opener. `true` closes it on Escape
   *  too; without it the owner handles Escape. `false` turns all of it off. */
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
  manageFocus,
  className,
  onKeyDown,
  ...props
}, ref) {
  const frame = useRef<HTMLDialogElement>(null);
  useImperativeHandle(ref, () => frame.current as HTMLElement, []);
  const subtitleId = useId();
  const description = describeWithSubtitle && subtitle ? subtitleId : undefined;
  const keepsFocus = manageFocus !== false;
  const dialogKey = useDialogFocus(frame, manageFocus ? onClose : undefined, onKeyDown, keepsFocus);

  const isContentSheet = useContext(IsContentSheet);
  const isScreen = useContext(IsScreen);
  return (
    <dialog open
      aria-modal="true"
      aria-label={title}
      aria-describedby={description}
      tabIndex={keepsFocus ? -1 : undefined}
      {...props}
      ref={frame}
      data-slot="dialog-content"
      onKeyDown={keepsFocus ? dialogKey : onKeyDown}
      className={cn(
        'flex min-h-0 flex-1 flex-col overflow-hidden rounded-none border-t border-accent bg-panel',
        !isContentSheet && 'pt-(--layout-safe-top)',
        'pb-(--layout-safe-bottom) transition-[opacity,transform,translate,scale,rotate] duration-(--sheet-duration) ease-[cubic-bezier(0.22,0.61,0.36,1)] starting:translate-y-full starting:opacity-0 motion-reduce:transition-none sm:border sm:border-dialog-edge sm:duration-(--panel-duration) sm:starting:translate-y-2',
        isScreen ? 'sm:border-0' : 'sm:pt-0 sm:pb-0 sm:shadow-float',
        keepsFocus && 'outline-none',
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
    </dialog>
  );
});
DialogContent.displayName = 'DialogContent';
