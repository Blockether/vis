import {
  createContext,
  useContext,
  useId,
  useLayoutEffect,
  useRef,
  type KeyboardEvent,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { useEdgeBack } from '../../lib/edge-back';
import { CloseButton } from './button';
import { closeWith, overlayLayer, sessionLayer } from './layers';
import { LIST_EDGE, Text } from '@/components/ui/text';

/**
 * ONE DESKTOP BOX for every dialog: the same height, whatever is inside it.
 *
 * A dialog that sizes itself to its content makes the scrim jump — "Manage projects"
 * stood two-thirds of the window tall while the question beside it was a strip. Above
 * `sm:` they are the same rectangle and the CONTENT scrolls inside it; below it a
 * `full` sheet is simply the whole phone.
 */
const DIALOG_DESKTOP_HEIGHT = 'sm:h-[min(38rem,100%)]';

/**
 * WHETHER THE SHEET AROUND A `DialogFrame` STOPS AT ITS CONTENT — the one thing the
 * frame cannot see about itself. Such a sheet is welded to the BOTTOM edge and starts
 * partway down the glass, so there is no notch above it to clear: padding its top with
 * the safe-area inset hangs 47 dead pixels of panel paper over the title on every
 * iPhone. Default `false`, so a frame opened outside `Modal`, and the full-bleed sheet
 * that IS the whole phone, keep clearing the notch.
 */
const IsContentSheet = createContext(false);

/**
 * THE ONE MODAL: a FULL-SCREEN sheet on a phone, a fixed dialog over a scrim on a desktop.
 *
 * iOS taught the thumb that a surface which arrives from the bottom edge is the one
 * it can reach and flick away, so `Menu` already slid up from there while a dialog
 * with the very same job — "Manage projects" — dropped into the middle of the glass.
 * Two layers, two physics, one hand. The sheet wins below `sm:`: it takes the WHOLE
 * glass, owns both safe areas itself, and travels its own height on the way in.
 *
 * `Menu` is the other half of that contract — a sheet on a phone, a popover under
 * the control it came from. Between them they are every layer this app puts over
 * itself, so no screen writes the safe-area scrim out by hand again; two of them
 * had already drifted into two copies of the same forty characters.
 */
export function Modal({
  onDismiss,
  size = 'full',
  within = 'app',
  children,
}: {
  onDismiss: () => void;
  /**
   * `full` is the screen: a list, a browser, anything that wants every pixel.
   *
   * `fit` is a short task: a confirmation that should stop at its content. It
   * rises from the bottom edge on a phone.
   *
   * `wide` is for the application's two-column settings (this device and the
   * machines). Same scrim, same physics, same desktop width, but a fixed
   * desktop height. Below `sm:` the columns stack and stop at content.
   *
   * `split` is a search: the sessions found beside the messages that matched, or
   * a scoped settings catalog with its search field. It is the whole phone, like
   * `full`, so neither a late answer nor a query moves the box. From `sm:` up it
   * takes the width of `wide` at the fixed desktop height.
   */
  size?: 'full' | 'fit' | 'wide' | 'split';
  /**
   * WHAT THE DIALOG STANDS OVER. `app` is every dialog that belongs to the whole
   * application — settings, the machine fleet, a confirmation — and it covers the
   * shell.
   *
   * `session` is a dialog about ONE session, and it stands in that session's pane
   * instead. On a desk that is a list and a transcript side by side, an opened run,
   * a parked question and the pick of the model THIS session runs on have no business
   * dimming the list beside them. A `full` or `wide` one takes every pixel of that pane —
   * the pane is already the bound the desktop box exists to impose — while `fit`
   * stops at its content, centred in the pane it belongs to.
   */
  within?: 'app' | 'session';
  children: ReactNode;
}) {
  const { host: portalHost, position } = within === 'session' ? sessionLayer() : overlayLayer();
  const dismissOnClick = useRef(false);
  // BACK IS A STROKE IN HERE TOO. A dialog that took the glass is a place the reader
  // arrived at, and a finger drawn in from its left edge is how the phone in their hand
  // says "back" — so the box rides the finger and the lift dismisses it, exactly as the
  // same stroke leaves a session. This box IS the layer on top: it drags where it
  // stands, and what it uncovers is already behind it, so nothing waits under.
  const { pane: edgeBack } = useEdgeBack(onDismiss, { isLayer: true });
  // ONLY `full` AND `split` PAPER THE WHOLE PHONE. Reported over settings on an iPhone: with the
  // application fold closed and three machines listed, two thirds of the glass below the
  // last row was blank panel. A sheet that stops at its content rises from the bottom
  // edge instead, and its ceiling is the glass minus the notch it never stands under.
  const stopsAtContent = size !== 'full' && size !== 'split';
  // A DIALOG THAT BELONGS TO ONE SESSION TAKES THAT SESSION WHOLE. The desktop box keeps a
  // question from papering the window, but a session layer is already bounded by the pane it
  // stands in, so the same cap left an opened run as a small window in the middle of a pane it
  // could have had. Reported: opening a live run should fill the session it belongs to.
  const fillsPane = within === 'session' && !stopsAtContent;
  // A SHEET STANDS ON THE BOTTOM EDGE, keyboard or not. Reported on an iPhone: a sheet
  // with a one-time code floated above an empty band that waited for the keyboard, and
  // the band never matched the pad that rose. The keyboard pins the shell, and the sheet
  // rides that pin.
  const phoneCeiling = 'max-h-[calc(100%-env(safe-area-inset-top))]';
  const boxHeight = stopsAtContent
    ? `${phoneCeiling} ${size === 'fit' ? 'sm:h-auto' : DIALOG_DESKTOP_HEIGHT}`
    : fillsPane
      ? 'sm:h-full'
      : DIALOG_DESKTOP_HEIGHT;
  const desktopWidth = size === 'wide' || size === 'split'
    ? 'sm:max-w-4xl mouse:max-w-6xl'
    : 'sm:max-w-xl';
  const boxWidth = fillsPane ? 'sm:max-w-none' : desktopWidth;

  return createPortal(
    <div
      className={`${position} inset-0 z-50 flex justify-center transition-opacity duration-200 starting:opacity-0 motion-reduce:transition-none sm:items-center sm:pb-[max(1rem,env(safe-area-inset-bottom))] sm:pl-[max(1rem,env(safe-area-inset-left))] sm:pr-[max(1rem,env(safe-area-inset-right))] sm:pt-[max(1rem,env(safe-area-inset-top))] ${
        stopsAtContent ? 'items-end' : 'items-stretch'
      }`}
      role="presentation"
      onPointerDown={(event) => {
        dismissOnClick.current = event.target === event.currentTarget;
      }}
      onClick={(event) => {
        if (dismissOnClick.current && event.target === event.currentTarget) onDismiss();
        dismissOnClick.current = false;
      }}
    >
      {/* ONE SIZE. On the phone a full dialog IS the screen — full bleed, full height,
          so a list inside it gets every pixel the glass has and the verbs at its
          foot are always in the same place. From `sm:` up every dialog that asks one
          question is the same box (`sm:max-w-xl`, `DIALOG_DESKTOP_HEIGHT`): a question
          and a file browser that open over the same screen used to be two different
          rectangles.

          A `fit` dialog is one exception, and it is a SIZE rather than a second
          modal: same scrim, same physics, same box — it simply stops at its content.
          Its ceiling is the glass MINUS the notch: a sheet that stops at its content
          clears no notch itself (`IsContentSheet`), so one grown to its cap — fifteen
          provider presets — would otherwise stand its title under the clock.
          `wide` is the other, and it is a LAYOUT rather than a mood: settings stands
          two columns wide, and 36rem split in half is two columns of nothing.
          `wide` stops at content on the phone, where a short fleet otherwise left
          the glass below the last row as blank paper. `split` is a search: `wide`
          on a desk, `full` on a phone.

           A dialog that stands in ONE SESSION is the third, and it is a PLACE rather than
           a size: its layer is the session pane, not the window, so the box takes all of
           it. The question rectangle inside a pane is a small window in the middle of one.

          The scrim is settings' own — its width (`sm:max-w-xl`) and its fade, which
          arrives rather than snaps on. What it no longer carries is PAINT. Reported,
          with settings open over a live session: every arriving message made the picker
          inside the dialog flicker. A `backdrop-filter` re-rasterises everything it
          covers and everything stacked above it whenever the page beneath changes, and
          a streaming transcript changes on nearly every frame — so the blur dragged the
          dialog and its open lists through the transcript's repaint. The ink wash went
          with it, by the same call: a dialog stands OVER the application without
          painting on it, and every box carries its own paper. */}
      <div
        ref={edgeBack}
        className={`flex w-full flex-col ${boxWidth} ${boxHeight}`}
        role="presentation"
        onClick={(event) => event.stopPropagation()}
      >
        <IsContentSheet.Provider value={stopsAtContent}>{children}</IsContentSheet.Provider>
      </div>
    </div>,
    portalHost,
  );
}

/**
 * The header of an app that fills a pane beside the chat, drawn like the tab bar of
 * the T3 Code diff panel: a light row with the app's name as a chip, its state, its
 * verbs and the way out. A pane stands beside the chat, not over it, so it does not
 * wear the dark band of a dialog.
 */
export function PaneHeader({
  title,
  subtitle,
  leading,
  actions,
  wrapActions = false,
  onClose,
  closeLabel,
}: {
  title: ReactNode;
  subtitle?: ReactNode;
  /** A Back control before the name. */
  leading?: ReactNode;
  /** `BandButton` cells; the header draws them as 28px squares. */
  actions?: ReactNode;
  wrapActions?: boolean;
  onClose?: () => void;
  closeLabel?: string;
}) {
  return (
    // The height of the session header beside it, so the way out stands on the line of
    // the header's icons (user report: the close button stood 4px higher).
    <header role="presentation" className={`pane-header flex shrink-0 items-center gap-1 px-2 text-fg ${wrapActions ? 'app-header-wrap min-h-13' : 'h-13'}`}>
      {leading}
      <h2 className="pane-header-title flex h-6 min-w-0 shrink items-center rounded-none bg-hover px-2 text-[12px] leading-4 font-medium">
        <span className={wrapActions ? '[overflow-wrap:anywhere]' : 'truncate'}>{title}</span>
      </h2>
      {subtitle && (
        <div className="pane-header-title min-w-0 truncate px-1 text-[12px] leading-4 text-dialog-hint">{subtitle}</div>
      )}
      <span className="flex-1" />
      {actions}
      {onClose && closeLabel && <CloseButton label={closeLabel} onClick={onClose} />}
    </header>
  );
}

/**
 * THE HEADER OF EVERY SURFACE THAT OPENS OVER ANOTHER, and there is only one of it.
 *
 * There were seven, and no two agreed. Two heights (36px and 48px), two alignments
 * (a centred title in `DialogFrame` and the artifact overlay; a left title with a
 * subtitle in machine settings, application settings, the model picker and the paste
 * editor), two paddings, and four close buttons hand-built at the call site in two
 * different boxes — none of them the shared `CloseButton`.
 *
 * Left wins, because it is the only one of the two shapes that can hold a SUBTITLE,
 * and four of the seven needed one — the gateway a setting belongs to, the model
 * currently pinned, which pasted block is being edited. Centring also cost `px-12` of
 * dead space on both sides to clear a close button that is welded to one of them.
 *
 * The band is the list's own (`min-h-12 mouse:min-h-9`), so a dialog's header and a
 * machine's header are the same height on the same screen. The frame and band have
 * square corners; the lower edge stays full width so the scrolling body meets it
 * on one exact seam.
 */
export function DialogHeader({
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
  className = '',
}: {
  title: ReactNode;
  /** For a surface labelled by `aria-labelledby` rather than `aria-label`. */
  titleId?: string;
  subtitle?: ReactNode;
  subtitleId?: string;
  wrapActions?: boolean;
  /** Keep the title accessible without a visible headline above the subtitle. */
  isTitleHidden?: boolean;
  /** Keep a filename on one line. The full title remains accessible. */
  isTitleTruncated?: boolean;
  /**
   * What this band OFFERS, standing between the name and the way out: `BandButton`
   * cells, and nothing else. A dialog's own verbs used to be a docked footer under
   * the body — the model picker's `Refresh` and `Manage providers` sat a screenful
   * of empty panel below the last row they act on. In the band they are cells of
   * the same run the ✕ ends, so all three are the band's height.
   */
  actions?: ReactNode;
  /** The way out. Both halves travel together — see the union below. */
  /**
   * This band is the TOP of the screen, so it clears the notch itself. The desktop
   * has no inset to clear and drops the padding again.
   *
   * THE INSET STANDS ABOVE THE BAND'S OWN ROW, NEVER INSIDE IT (`box-content`).
   * `min-h-12` is a BORDER-BOX minimum, so the safe-area padding was SUBTRACTED from
   * the band: measured on the image viewer at 390px with a 47px top inset, the band
   * came out 77px instead of 47+48, its row collapsed to the 30px the title happened
   * to need, and `CloseButton isBand` — which stretches to that row — shipped 48x30
   * instead of the 48x48 square it is on every other header, under the app's own
   * 44px minimum for the one gesture that leaves a screen. Reported as the heading
   * having the wrong height and the close being a different box from everywhere else.
   */
  isUnderNotch?: boolean;
  /**
   * This band opens OVER another dialog's band, so it draws the hairline that
   * tells the two of them apart — an artifact opened inside the artifacts sheet.
   */
  isStacked?: boolean;
  /**
   * A file viewer leads with the way out and ends with the file's verbs, as Preview,
   * Quick Look and every PDF reader do. The close then never stands one cell from Share,
   * where a slip of the pointer closed the file instead of sending it. The leading way out
   * is a back chevron: it returns to the screen under the viewer.
   */
  isCloseLeading?: boolean;
  /**
   * This band covers the app bar at the top of the window, so it takes the app bar's
   * part on the macOS desktop: it has the app bar's height, makes room for the traffic
   * lights and drags the window.
   */
  isWindowTop?: boolean;
  /** A `BandButton` cell before the title, such as Back to the chat. */
  leading?: ReactNode;
  /** Placement only; the band's own face is fixed. */
  className?: string;
} & (
  | {
      onClose: () => void;
      /**
       * The way out is icon-only, so its name is not optional, and three of these
       * bands can stand over one another: a plain "Close" names all three the same
       * and a screen reader cannot tell the human which one it is on. Say what it
       * closes — "Close model picker", "Close report.pdf".
       */
      closeLabel: string;
    }
  | { onClose?: undefined; closeLabel?: undefined }
)) {
  return (
    <header
      role="presentation"
      data-tauri-drag-region={isWindowTop || undefined}
      className={`flex min-h-12 shrink-0 items-stretch overflow-hidden bg-dialog-title text-dialog-title-foreground mouse:min-h-9 ${
        isUnderNotch ? 'box-content pt-[env(safe-area-inset-top)] sm:pt-0' : ''
      } ${isWindowTop ? 'titlebar:min-h-12 titlebar:pl-20' : ''} ${isStacked ? 'border-t border-dialog-title-foreground/20' : ''} ${wrapActions ? 'app-header-wrap' : ''} ${className}`}
    >
      {isCloseLeading && onClose && closeLabel && (
        <CloseButton isBand isLeading label={closeLabel} onClick={onClose} />
      )}
      {leading}
      <div data-tauri-drag-region={isWindowTop || undefined} className={`min-w-0 flex-1 self-center py-1.5 ${LIST_EDGE}`}>
        {/* File names keep one row. Questions can wrap to three lines. */}
        <h2
          id={titleId}
          className={
            isTitleHidden
              ? 'sr-only'
              : `font-mono text-title font-semibold tracking-normal ${isTitleTruncated ? 'truncate' : 'line-clamp-3'}`
          }
          title={typeof title === 'string' ? title : undefined}
        >
          {title}
        </h2>
        {subtitle && (
          <Text id={subtitleId} as="p" variant="meta" ink="inherit" className="truncate">
            {subtitle}
          </Text>
        )}
      </div>
      {/* What the band OFFERS, before the way out and in cells of the band's own,
          standing the band's full height. */}
      {actions}
      {/* The two travel together by type; the second test is what TypeScript needs
          to see it, because a destructured union does not narrow on its own. */}
      {!isCloseLeading && onClose && closeLabel && (
        <CloseButton isBand label={closeLabel} onClick={onClose} />
      )}
    </header>
  );
}

export function DialogFrame({
  title,
  subtitle,
  describeWithSubtitle = false,
  wrapActions = false,
  isTitleHidden = false,
  actions,
  leading,
  children,
  footer,
  onClose,
  closeLabel,
  manageFocus = false,
  className = '',
}: {
  title: string;
  /** The line under the title — which machine, which model, which paste. */
  subtitle?: ReactNode;
  describeWithSubtitle?: boolean;
  wrapActions?: boolean;
  /** Keep the title accessible without a visible headline above the subtitle. */
  isTitleHidden?: boolean;
  /**
   * What this band OFFERS, standing between the name and the way out: `BandButton`
   * cells, and nothing else. A dialog's own verbs used to be a docked footer under
   * the body — the model picker's `Refresh` and `Manage providers` sat a screenful
   * of empty panel below the last row they act on. In the band they are cells of
   * the same run the ✕ ends, so all three are the band's height.
   */
  actions?: ReactNode;
  leading?: ReactNode;
  children: ReactNode;
  footer?: ReactNode;
  onClose?: () => void;
  /**
   * What LEAVING does, when it is not simply "Close <title>": the human-input
   * dialog's way out CANCELS the request it is asking about.
   */
  closeLabel?: string;
  /** Keep Tab and Escape in the dialog and return focus to the opener on close. */
  manageFocus?: boolean;
  className?: string;
}) {
  const frame = useRef<HTMLElement>(null);
  const subtitleId = useId();
  const description = describeWithSubtitle && subtitle ? subtitleId : undefined;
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

  const dialogKey = (event: KeyboardEvent<HTMLElement>) => {
    if (event.defaultPrevented || event.nativeEvent.isComposing) return;
    const dialog = event.currentTarget;
    if (!dialog.contains(event.target as Node)) return;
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

  // A sheet that stops at its content starts partway down the glass, so the notch
  // is not above it and the top inset is dead space (`IsContentSheet`).
  const isContentSheet = useContext(IsContentSheet);
  return (
    <section
      className={`flex min-h-0 flex-1 flex-col overflow-hidden rounded-none border-t border-accent bg-panel ${
        isContentSheet ? '' : 'pt-[env(safe-area-inset-top)]'
      } pb-[env(safe-area-inset-bottom)] transition-[opacity,transform,translate,scale,rotate] duration-300 ease-[cubic-bezier(0.22,0.61,0.36,1)] starting:translate-y-full starting:opacity-0 motion-reduce:transition-none sm:border sm:border-dialog-edge sm:pt-0 sm:pb-0 sm:shadow-float sm:duration-200 sm:starting:translate-y-2 ${manageFocus ? 'outline-none' : ''} ${wrapActions ? 'app-header-container' : ''} ${className}`}
      role="dialog"
      aria-modal="true"
      aria-label={title}
      aria-describedby={description}
      {...(manageFocus ? { ref: frame, tabIndex: -1, onKeyDown: dialogKey } : {})}
    >
      {/* A dialog knows its own title, so it is never told the name of its own way
          out — five surfaces used to hand a screen reader the same two words. */}
      <DialogHeader
        title={title}
        leading={leading}
        subtitle={subtitle}
        subtitleId={description}
        wrapActions={wrapActions}
        isTitleHidden={isTitleHidden}
        actions={actions}
        {...closeWith(onClose, closeLabel ?? `Close ${title}`)}
      />
      {/* A COLUMN, so a dialog that lays out its own regions gets a scrolling body and
          a docked footer. It used to be one plain scroll box: "Manage projects" put its
          own `flex-1` list and its own `New folder` / `Use project` footer inside it,
          nothing established a column, so the list grew to its content and the two verbs
          the sheet exists for scrolled off the bottom of it. */}
      <div className="flex min-h-0 flex-1 flex-col overflow-y-auto overscroll-contain border-t border-edge-strong">
        {children}
      </div>
      {footer && (
        <footer className="shrink-0 border-t border-edge-strong bg-panel-2 px-4 py-2 font-mono text-meta text-dialog-hint">
          {footer}
        </footer>
      )}
    </section>
  );
}
