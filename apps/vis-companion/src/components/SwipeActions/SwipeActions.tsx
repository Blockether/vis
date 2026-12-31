import { Separator } from '@/components/Separator/Separator';
import {
  Fragment,
  useCallback,
  useEffect,
  useImperativeHandle,
  useLayoutEffect,
  useRef,
  useState,
  type PointerEvent,
  type ReactNode,
  type RefObject,
} from 'react';
import { DIALOG_SELECTOR } from '@/lib/ui/layers';
import { flushSync } from 'react-dom';
import { CONTEXT_TRIGGER } from '@/lib/ui/navigator-style';
import { LIST_EDGE_END } from '@/lib/ui/navigator-style';
import { DotsIcon } from '@/components/Icons/Icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { Button } from '@/components/Button/Button';
import { COMPACT_MENU, MENU_WIDTH } from '@/lib/ui/menu-sizes';
import {
  menuPosition,
  pointerAnchor,
  type AnchorBox,
  type MenuPosition,
} from '@/lib/anchored-menu';
import { hasHardwarePointer } from '@/lib/pointer';
import { cn } from '@/lib/utils';

const SWIPE_ACTION_CLASS =
  'flex min-w-0 flex-1 flex-col items-center justify-center gap-(--layout-xs) border-l border-edge-strong px-(--layout-compact) face-app type-swipe-action emphasis-strong casing-heading spacing-action transition-colors focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none';

// Pair each fill with legible ink. Neutral actions use the row's hover fill.
const SWIPE_ACTION_TONE_CLASS = {
  neutral: 'bg-hover text-white',
  accent: 'bg-accent/15 text-accent-ink',
  danger: 'bg-err-surface text-err-ink',
};

/**
 * A ROW'S PRESS BELONGS TO THE WHOLE ROW.
 *
 * The pressable half is one cell beside the permanent trailing controls and the
 * desktop menu trigger, so a press painted on that button alone stopped at the
 * chevron: the row read as half-selected, its own trailing cell left standing on
 * unpressed paper. The row paints it here instead — the track carries the desktop
 * row, whose panel is `contents`, and the snap panel carries the touch one — so
 * every cell of the row wears the same paper. A pressable row marks itself with
 * `data-row-surface`; a row with no such control simply never lights up.
 *
 * `data-pressed` is what the press itself says: the row marks it on pointer down and
 * clears it on release, so the paper never waits on `:active` reaching the row and a
 * test can hold one press open. `:active` stays for the keyboard's own press.
 */
const ROW_PRESS_PAPER =
  'has-[[data-row-surface][data-pressed]]:bg-hover has-[[data-row-surface]:active]:bg-hover has-[[data-row-surface]:focus-visible]:bg-hover';

export interface SwipeAction {
  key: string;
  /** The caption ON the cell, and the shortest true word for it: `Star`, `Rename`, `Forget`. */
  label: string;
  /**
   * The full action name for assistive technology and tooltips.
   * Cells share the available row width, up to 72px each. Keep captions short.
   */
  name?: string;
  icon: ReactNode;
  /**
   * What the action MEANS, in colour. The SLAB carries the meaning and the INK
   * carries the caption: `accent` is the amber a star wears — a yellow-tinted
   * cell around a brand-yellow glyph, so "Star" can never read as one more
   * neutral verb beside "Rename" — and `danger` is the red one. A `neutral` verb
   * means nothing in colour, so it takes the row's own hover paper and the
   * theme's ink, and ONE rule — the list's `edge-strong` — divides every cell.
   *
   * Neither slab lends its own colour to the 9px caption on it. `--palette-accent`
   * (#ffc420) and `--palette-err` (#dc2626) are FILLS: as text on their own 15% tint
   * they measure 1.37:1 and 3.50:1, under the 4.5:1 a caption owes, and the
   * amber one arrived as a smear rather than a word. The palette splits each
   * one for exactly this — `accent-ink` reads 6.4:1 and `err-ink` 5.4:1 on the
   * same cells. Hover leaves these semantic surfaces and their paired ink intact.
   */
  tone?: 'neutral' | 'accent' | 'danger';
  /** Desktop groups sort by number. The swipe tray keeps the supplied order. */
  menuGroup?: number;
  /**
   * Run the verb. The cell that was pressed comes with it, so a verb that opens a
   * menu can hang it under the thing the thumb actually touched — the row's own
   * strip is gone by the time the menu paints.
   */
  onSelect: (anchor: HTMLElement, onBack?: () => void) => void;
}

/**
 * ONE ROW IS OPEN AT A TIME, in the whole app.
 *
 * Two drawers standing open in one list is a list with two right edges: the eye
 * reads the second one as the shape of the list rather than as a row waiting for
 * an answer, and a red `Delete` stays armed under a thumb that has already moved
 * on. Opening a row therefore closes whichever row was open — the same rule a
 * radio group has, kept at module scope because these rows are siblings in a
 * virtualised list and never share a provider.
 */
let openDrawer: (() => void) | null = null;

/** How far a finger moves before the row takes it as a sideways slide or as the list's scroll. */
const SLIDE_SLOP_PX = 8;

/** A release faster than this, in px per ms, opens or shuts the row in the way it moved. */
const FLICK_PX_PER_MS = 0.3;

/** A finger that rests this long before it lifts makes no flick. */
const FLICK_REST_MS = 150;

/** How long the row takes to settle open or shut after the finger lifts. */
const SETTLE_MS = 200;

/** A click this soon after a slide ends that slide. It is not a press. */
const SLIDE_CLICK_MS = 400;

/** One finger on a row, from its first contact to its release. */
interface Slide {
  pointerId: number;
  x: number;
  y: number;
  /** The row's offset when the finger landed: the open width, or 0. */
  from: number;
  offset: number;
  /** The finger moved sideways past the slop, so the row follows it. */
  isSliding: boolean;
  at: number;
  /** Px per ms toward open, smoothed over the last moves. */
  velocity: number;
}

/** Does this reader want the motion at all? */
function wantsMotion(): boolean {
  return !window.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
}

/** The row's menu asked for from somewhere other than its own trigger. */
export interface RowMenuHandle {
  /** Drop the menu at a point in the viewport — the cursor that asked for it. */
  openAt: (point: { x: number; y: number }) => void;
}

/** A pointer uses one persistent trigger; touch keeps the swipe drawer below. */
function RowActionMenu({
  actions,
  label,
  handle,
  compact,
}: {
  actions: SwipeAction[];
  label?: string;
  compact: boolean | 'visible';
  handle: RefObject<RowMenuHandle | null>;
}) {
  const width = compact ? COMPACT_MENU.width : MENU_WIDTH;
  const triggerRef = useRef<HTMLButtonElement>(null);
  const panelRef = useRef<HTMLDivElement>(null);
  const [at, setAt] = useState<MenuPosition | null>(null);
  // WHAT THE PANEL HANGS FROM, remembered. The re-place below asks the same question
  // again once the panel has a measured height, and a menu the cursor opened must not
  // walk back under the `⋯` it merely shares its actions with.
  const anchorRef = useRef<AnchorBox | null>(null);
  const openFrom = useCallback((anchor: AnchorBox) => {
    anchorRef.current = anchor;
    setAt(menuPosition(anchor, width));
  }, [width]);
  useImperativeHandle(
    handle,
    () => ({
      openAt: (point) => openFrom(pointerAnchor(point, width)),
    }),
    [openFrom, width],
  );
  const dismiss = useCallback(() => {
    anchorRef.current = null;
    setAt(null);
    triggerRef.current?.focus({ preventScroll: true });
  }, []);

  useLayoutEffect(() => {
    if (!at) return;
    const panel = panelRef.current?.closest(DIALOG_SELECTOR);
    const anchor = anchorRef.current ?? triggerRef.current?.getBoundingClientRect();
    const height = panel?.getBoundingClientRect().height;
    if (!height) return;
    const placed = menuPosition(anchor, width, undefined, height);
    if (!placed) return;
    if (placed.top !== at.top || placed.bottom !== at.bottom || placed.left !== at.left)
      setAt(placed);
  }, [at, width]);

  useEffect(() => {
    if (!at) return;
    panelRef.current?.querySelector('button')?.focus({ preventScroll: true });
    // ONLY A SCROLLER THAT CARRIES THE ROW CAN STRAND THIS PANEL. The listener
    // sits on the window in capture, so it hears every scroll in the document —
    // and a transcript following its end rewrites its own `scrollTop` on each
    // update it receives. Read as "the page moved", that shut the menu a reader
    // had open in a settings dialog standing over it, on every turn of a live
    // session. The panel is portaled to the document and never carries the
    // trigger either, so its own scrolling stays out of this by the same rule.
    const onScroll = (event: Event) => {
      const trigger = triggerRef.current;
      const scroller = event.target;
      if (trigger && scroller instanceof Node && scroller.contains(trigger)) dismiss();
    };
    window.addEventListener('resize', dismiss);
    window.addEventListener('scroll', onScroll, true);
    return () => {
      window.removeEventListener('resize', dismiss);
      window.removeEventListener('scroll', onScroll, true);
    };
  }, [at, dismiss]);

  const menuActions = at ? [...actions].sort((a, b) => (a.menuGroup ?? 0) - (b.menuGroup ?? 0)) : [];

  return (
    <>
      <Button
        size="icon"
        ref={triggerRef}
        className={compact === true ? CONTEXT_TRIGGER : undefined}
        aria-label={label ? `Actions for ${label}` : 'Row actions'}
        variant="ghost"
        aria-haspopup="dialog"
        aria-expanded={at !== null}
        onClick={(event) => openFrom(event.currentTarget.getBoundingClientRect())}
      >
        <DotsIcon className="size-(--icon-action)" />
      </Button>
      {at && (
        <DropdownMenu open onOpenChange={dismiss}><DropdownMenuContent label={label ? `${label} actions` : 'Row actions'} at={compact ? { ...at, width } : at}>
          <div
            ref={panelRef}
            onKeyDown={(event) => {
              if (event.key === 'Escape') {
                event.preventDefault();
                event.stopPropagation();
                dismiss();
              } else if (event.key === 'Tab') {
                const buttons = event.currentTarget.querySelectorAll('button');
                const first = buttons[0];
                const last = buttons[buttons.length - 1];
                if (event.shiftKey && document.activeElement === first) {
                  event.preventDefault();
                  last?.focus();
                } else if (!event.shiftKey && document.activeElement === last) {
                  event.preventDefault();
                  first?.focus();
                }
              }
            }}
          >
            {menuActions.map((action, index) => (
              <Fragment key={action.key}>
                {index > 0 && (menuActions[index - 1].menuGroup ?? 0) !== (action.menuGroup ?? 0) && (
                  <Separator orientation="horizontal" />
                )}
                <DropdownMenuItem
                  size={compact ? 'sm' : 'default'}
                  className={compact ? COMPACT_MENU.item : undefined}
                  title={action.name ?? action.label}
                  icon={action.icon}
                  variant={action.tone === 'danger' ? 'destructive' : 'default'}
                  onSelect={() => {
                    const anchor = triggerRef.current;
                    const origin = anchorRef.current;
                    dismiss();
                    if (anchor) action.onSelect(anchor, () => {
                      if (anchor.isConnected) openFrom(origin ?? anchor.getBoundingClientRect());
                    });
                  }}
                />
              </Fragment>
            ))}
          </div>
        </DropdownMenuContent></DropdownMenu>
      )}
    </>
  );
}

/** The layer of the page that holds `node`: the child of `body` above it. */
function pageOf(node: Element): Element {
  let layer = node;
  while (layer.parentElement && layer.parentElement !== document.body) layer = layer.parentElement;
  return layer;
}

/**
 * The click of a tap comes after its lift, when the open row is shut and listens no more.
 * That click goes nowhere too. A later click is a new press.
 */
function swallowClickOfLift(page: Element) {
  const liftAt = performance.now();
  const onClick = (event: MouseEvent) => {
    window.removeEventListener('click', onClick, true);
    if (performance.now() - liftAt > SLIDE_CLICK_MS) return;
    if (!(event.target instanceof Node) || !page.contains(event.target)) return;
    event.preventDefault();
    event.stopPropagation();
  };
  window.addEventListener('click', onClick, true);
}

/**
 * A ROW IS NEVER A NATIVE SCROLLER. The finger slides it, and the list keeps the only scroll.
 *
 * Regression, user reports (paraphrased: scrolling over a big group on the phone was
 * extremely slow, then a hard swipe over a 445-session group lagged and showed blank
 * stripes): each row's track was a horizontal scroll-snap scroller. WebKit carried each
 * one through the list's own scroll, and each change of which rows scrolled laid out the
 * whole list. With only still rows on screen as scrollers, the touch that starts or ends
 * a fling still took 40-60 ms. On an iOS 18.6 simulator, 12 flings over that group gave
 * 17 such frames, and 2 with no row scroller.
 *
 * So the track clips its row and is never a scroll container (`overflow: clip`). The page
 * pans only vertically over it (`touch-action: pan-y`), so a sideways drag reaches the row
 * as pointer moves. The row follows the finger with `translate` and settles open or shut
 * on release. A vertical drag is the list's scroll, and the browser cancels the pointer.
 */
/**
 * Shared row actions: a sliding drawer on touch and a vertical-dot dropdown
 * under a pointer. Only the trigger reserves desktop width, regardless of action
 * count. Permanent row controls stay mounted once, after the action trigger.
 */
export function SwipeActions({
  actions,
  children,
  isCurrent = false,
  isSelected = false,
  label,
  paper = 'panel',
  compactMenu = false,
  alignMenuWithHeader = false,
  trailing,
}: {
  actions: SwipeAction[];
  children: ReactNode;
  /** Paint the open row on the opaque touch panel so it stays visible over the drawer. */
  isCurrent?: boolean;
  /** The selected range must cover the whole row, including the touch panel and actions. */
  isSelected?: boolean;
  label?: string;
  /** Put a settings row's desktop menu mark on its header action rail. */
  compactMenu?: boolean | 'visible';
  alignMenuWithHeader?: boolean;
  /** Opaque touch-row paper; selected and standing rows keep their own states. */
  paper?: 'panel' | 'set-sessions';
  /** Permanent row controls: inside the touch panel, before the desktop menu trigger. */
  trailing?: ReactNode;
}) {
  const trackRef = useRef<HTMLDivElement>(null);
  const panelRef = useRef<HTMLDivElement>(null);
  const trayRef = useRef<HTMLDivElement>(null);
  const menuRef = useRef<RowMenuHandle | null>(null);
  const [open, setOpen] = useState(false);
  // THE DRAWER IS LAID OUT FROM THE FIRST SLIDE OR FOCUS, NOT WITH THE ROW. Its verbs are
  // 42 of the 77 nodes in each session row, and WebKit laid them all out on every relayout
  // of a long list: hidden, phone layout went from 73 to 39 ms on 526 rows.
  //
  // Regression, user report (paraphrased: a press on a machine's chevron sometimes did not
  // open it): the drawer was shown on pointer down. iOS WebKit reads a tap that shows new
  // controls as a hover and sends no click, so the first tap on each row went nowhere.
  // A slide shows the drawer at its start and measures it in the same move.
  const [hasVerbs, setHasVerbs] = useState(false);
  const slide = useRef<Slide | null>(null);
  /** When the last slide ended, so the click that follows it goes nowhere. */
  const slidAt = useRef(-Infinity);

  /** Put the row and its drawer `offset` px to the left. Only this changes their place. */
  const place = useCallback((offset: number, isAnimated: boolean) => {
    for (const element of [panelRef.current, trayRef.current]) {
      if (!element) continue;
      element.style.transition =
        isAnimated && wantsMotion() ? `translate ${SETTLE_MS}ms ease-out` : '';
      element.style.translate = offset > 0 ? `${-offset}px` : '';
    }
  }, []);

  // CLOSED IS A FACT. `open` and the row's offset change together, in one call, and
  // nothing else moves the row: a re-sort that moves the row's node keeps its inline
  // offset. A verb closes at once, because starring moves the row in the same commit.
  //
  // Regression, user report about the star on iOS (paraphrased: the star did not show
  // until the row slid a second time): the native track was free to drop an animated
  // close or to reset its offset without an event, so the strip and `open` disagreed.
  const close = useCallback(
    (isAnimated = true) => {
      setOpen(false);
      place(0, isAnimated);
    },
    [place],
  );

  // An open drawer is a modal-ish state: Escape closes it, scrolling the list
  // away from it closes it, a press outside it closes it, and opening another row
  // closes it — otherwise a forgotten row keeps a delete button armed under the
  // user's thumb.
  useEffect(() => {
    if (!open) return;
    if (openDrawer !== close) openDrawer?.();
    openDrawer = close;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      close();
    };
    const onScroll = (event: Event) => {
      // The LIST moving under an open row closes it; a scroller that does not
      // carry the row does not. A live transcript rewrites its own `scrollTop` on
      // every update the session receives, and must not shut a row on another screen.
      const track = trackRef.current;
      const scroller = event.target;
      if (!track) return;
      if (scroller instanceof Node && scroller.contains(track)) close();
    };
    // A press outside the open row only shuts it, as a press on the row does: it goes
    // nowhere. A menu or a dialog stands in its own layer and answers its own presses.
    const pageOfPress = (event: Event) => {
      const track = trackRef.current;
      const target = event.target;
      if (!track || !(target instanceof Node) || track.contains(target)) return null;
      const page = pageOf(track);
      return page.contains(target) ? page : null;
    };
    const onOutsideClick = (event: MouseEvent) => {
      if (!pageOfPress(event)) return;
      event.preventDefault();
      event.stopPropagation();
      close();
    };
    // A button can read its press on the lift of the finger, before the click, and iOS
    // can send no click at all. A prevented lift is no press for such a button.
    const onOutsideLift = (event: Event) => {
      const page = pageOfPress(event);
      if (!page) return;
      event.preventDefault();
      swallowClickOfLift(page);
      close();
    };
    window.addEventListener('keydown', onKey);
    window.addEventListener('scroll', onScroll, true);
    window.addEventListener('click', onOutsideClick, true);
    window.addEventListener('pointerup', onOutsideLift, true);
    return () => {
      if (openDrawer === close) openDrawer = null;
      window.removeEventListener('keydown', onKey);
      window.removeEventListener('scroll', onScroll, true);
      window.removeEventListener('click', onOutsideClick, true);
      window.removeEventListener('pointerup', onOutsideLift, true);
    };
  }, [open, close]);

  const trayWidth = () => trayRef.current?.offsetWidth ?? 0;

  /** The finger lifts or the browser takes it: settle open or shut. */
  const release = (event: PointerEvent<HTMLDivElement>, isLift: boolean) => {
    const current = slide.current;
    if (!current || current.pointerId !== event.pointerId) return;
    slide.current = null;
    if (!current.isSliding) return;
    const now = performance.now();
    slidAt.current = now;
    const width = trayWidth();
    // A finger that rests before it lifts has no speed left to give.
    const isFresh = now - current.at < FLICK_REST_MS;
    const isFlick = isLift && isFresh && Math.abs(current.velocity) >= FLICK_PX_PER_MS;
    const isOpening = isFlick ? current.velocity > 0 : current.offset > width / 2;
    if (!isOpening) {
      close();
      return;
    }
    place(width, true);
    setOpen(true);
  };

  if (actions.length === 0) {
    if (!trailing) return <>{children}</>;
    return (
      <div className={`grid grid-cols-[minmax(0,1fr)_auto] ${isSelected ? 'bg-accent/15' : ''} ${ROW_PRESS_PAPER}`}>
        {children}
        {trailing}
      </div>
    );
  }

  return (
    <div
      ref={trackRef}
      data-swipe-track=""
      onKeyDown={(event) => {
        if (event.defaultPrevented || !hasHardwarePointer() || event.target instanceof HTMLInputElement) return;
        if (event.key !== 'ContextMenu' && !(event.shiftKey && event.key === 'F10')) return;
        event.preventDefault();
        const rect = event.currentTarget.getBoundingClientRect();
        menuRef.current?.openAt({ x: rect.left, y: rect.bottom });
      }}
      onPointerDown={(event) => {
        if (event.pointerType === 'mouse' || !event.isPrimary) return;
        // A text field in the row keeps its own drag for the caret and the selection.
        if (event.target instanceof Element && event.target.closest('input, textarea')) return;
        const from = open ? trayWidth() : 0;
        slide.current = {
          pointerId: event.pointerId,
          x: event.clientX,
          y: event.clientY,
          from,
          offset: from,
          isSliding: false,
          at: performance.now(),
          velocity: 0,
        };
      }}
      onPointerMove={(event) => {
        const current = slide.current;
        if (!current || current.pointerId !== event.pointerId) return;
        const across = current.x - event.clientX;
        if (!current.isSliding) {
          const down = Math.abs(event.clientY - current.y);
          // The list's scroll: the browser takes this finger and cancels the pointer.
          if (down >= SLIDE_SLOP_PX && down >= Math.abs(across)) {
            slide.current = null;
            return;
          }
          if (Math.abs(across) < SLIDE_SLOP_PX) return;
          if (!hasVerbs) flushSync(() => setHasVerbs(true));
          if (trayWidth() === 0) return;
          current.isSliding = true;
          event.currentTarget.setPointerCapture?.(event.pointerId);
          // Another open row shuts the moment this one starts to move.
          if (openDrawer !== close) openDrawer?.();
        }
        const offset = Math.min(trayWidth(), Math.max(0, current.from + across));
        const now = performance.now();
        const elapsed = now - current.at;
        if (elapsed > 0) {
          current.velocity = 0.8 * ((offset - current.offset) / elapsed) + 0.2 * current.velocity;
        }
        current.offset = offset;
        current.at = now;
        place(offset, false);
      }}
      // A keyboard or a screen reader reaches the row first, so its verbs are shown next.
      onFocusCapture={() => {
        if (!hasVerbs) setHasVerbs(true);
      }}
      onPointerUp={(event) => release(event, true)}
      onPointerCancel={(event) => release(event, false)}
      // A slide is not a press: the click that can follow its release goes nowhere.
      onClickCapture={(event) => {
        if (performance.now() - slidAt.current > SLIDE_CLICK_MS) return;
        event.preventDefault();
        event.stopPropagation();
      }}
      // Touch uses the swipe drawer. Leave long presses to the platform.
      onContextMenu={(event) => {
        // React also bubbles events from the menu portal outside the row.
        if (!(event.target instanceof Node) || !event.currentTarget.contains(event.target)) return;
        if (!hasHardwarePointer() || event.target instanceof HTMLInputElement) return;
        event.preventDefault();
        menuRef.current?.openAt({ x: event.clientX, y: event.clientY });
      }}
      className={`group/swipe flex touch-pan-y overflow-clip ${isSelected ? 'bg-accent/15' : ''} ${ROW_PRESS_PAPER}`}
    >
      {/* Touch keeps content and permanent controls in one full-width panel.
          Desktop ends the row with its menu trigger and stands the permanent controls
          one slot inside it, the two cells every header in the list uses. */}
      <div
        ref={panelRef}
        onKeyDownCapture={(event) => {
          if (!open || (event.key !== 'Enter' && event.key !== ' ')) return;
          event.preventDefault();
          event.stopPropagation();
          close();
        }}
        className={`grid w-full shrink-0 grid-cols-[minmax(0,1fr)_auto] mouse:contents ${isSelected ? 'bg-accent/15' : isCurrent ? 'bg-standing' : paper === 'set-sessions' ? 'bg-set-sessions' : 'bg-panel'} ${ROW_PRESS_PAPER}`}
        onClickCapture={(event) => {
          // While the drawer is open the row itself is a dismiss target, never a
          // navigation: a thumb resting on it must not open the session.
          if (!open) return;
          event.preventDefault();
          event.stopPropagation();
          close();
        }}
      >
        <div className="grid min-w-0 grid-cols-[minmax(0,1fr)] mouse:flex-1">{children}</div>
        {trailing && <div className="flex shrink-0">{trailing}</div>}
      </div>
      <DesktopRowMenu {...{ compactMenu, alignMenuWithHeader, actions, label, menuRef }} />
      {/* Layout sizes every action at the first touch, before the slide. A slide does not change
          these widths; only the row width or action count can change them. A focus
          that reaches a verb opens the drawer, so the clip never hides it. */}
      <ActionTray {...{ trayRef, hasVerbs, actions, label, open, place, trayWidth, setOpen, close }} />
    </div>
  );
}

function ActionTray({ trayRef, hasVerbs, actions, label, open, place, trayWidth, setOpen, close }: {
  trayRef: RefObject<HTMLDivElement | null>;
  hasVerbs: boolean;
  actions: SwipeAction[];
  label: string | undefined;
  open: boolean;
  place: (offset: number, isAnimated: boolean) => void;
  trayWidth: () => number;
  setOpen: React.Dispatch<React.SetStateAction<boolean>>;
  close: (isAnimated?: boolean) => void;
}) {
  return (
    <div
      ref={trayRef}
      className={`${hasVerbs ? 'flex' : 'hidden'} min-w-0 max-w-full shrink-0 mouse:hidden`}
      style={{ width: `${actions.length * 4.5}rem` }}
      role="group"
      aria-label={label ? `${label} actions` : 'Row actions'}
      onFocus={() => {
        if (open) return;
        place(trayWidth(), false);
        setOpen(true);
      }}
    >
      {actions.map((action) => (
        <Button
          key={action.key}
          variant="plain"
          nativeClick
          className={cn(SWIPE_ACTION_CLASS, SWIPE_ACTION_TONE_CLASS[action.tone ?? 'neutral'])}
          type="button"
          aria-label={action.name ?? action.label}
          title={action.name ?? action.label}
          onClick={(event) => {
            const anchor = event.currentTarget;
            close(false);
            action.onSelect(anchor);
          }}
        >
          <span aria-hidden="true">{action.icon}</span>
          {/* The label's box is its ink: a taller line box left more room under it than over the icon. */}
          <span className="max-w-full truncate rhythm-icon">{action.label}</span>
        </Button>
      ))}
    </div>
  );
}

function DesktopRowMenu({ compactMenu, alignMenuWithHeader, actions, label, menuRef }: {
  compactMenu: boolean | 'visible';
  alignMenuWithHeader: boolean;
  actions: SwipeAction[];
  label: string | undefined;
  menuRef: RefObject<RowMenuHandle | null>;
}) {
  return (
    <div
      className={compactMenu === true ? 'hidden mouse:contents' : `hidden shrink-0 items-center mouse:flex ${alignMenuWithHeader ? 'w-10 sm:w-12 justify-center' : LIST_EDGE_END}`}
    >
      <RowActionMenu compact={compactMenu} actions={actions} label={label} handle={menuRef} />
    </div>
  );
}
