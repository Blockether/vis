import {
  memo,
  useCallback,
  useEffect,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
  type FocusEvent as ReactFocusEvent,
  type MouseEvent as ReactMouseEvent,
  type PointerEvent as ReactPointerEvent,
} from 'react';
import {
  CANVAS_FAR_ZOOM,
  canvasFlow,
  canvasFrameHeight,
  keptCanvasLayout,
  canvasTarget,
  canvasZoomedAt,
  type CanvasCamera,
  type CanvasLayout,
  type CanvasMeasure,
} from '@/lib/canvas';
import { distance, midpoint, wheelFactor, type Point, type Size } from '@/lib/zoom-pan';
import type { LiveNodeOf } from '@/lib/live-view';
import type { ViewCanvasPattern, ViewThread } from '@/lib/wire.generated';
import { CanvasArrowLabels, CanvasArrows } from '@/components/CanvasArrows/CanvasArrows';
import type { AppNodeActions } from '@/lib/ui/app-node-actions';
import { CanvasItem, type CanvasTalkState, type CanvasToneMark } from '@/components/CanvasItem/CanvasItem';
import { CanvasThreads } from '@/components/CanvasThreads/CanvasThreads';
import { AppIcon, MinusIcon, PlusIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

/** The tallest frame. The style sheet also holds the frame under 70% of the screen. */
const MAX_HEIGHT = 640;
/** The inset below the controls and the gap above them. */
const BAR_INSET = 16;
/** The marks of the paper stand this far apart at full size. */
const GRID = 24;
/** A pointer that travelled less than this pressed a card and did not move the board. */
const DRAG_START = 4;
/** One press of a zoom button. */
const ZOOM_STEP = 1.25;
const ZOOM_SETTLE_MS = 120;

/** The paper of the board for each pattern. `plain` has none. */
const PAPER: Record<ViewCanvasPattern, string | undefined> = {
  dots: 'radial-gradient(var(--palette-line2) 1px, transparent 1px)',
  grid: 'linear-gradient(var(--palette-line) 1px, transparent 1px), linear-gradient(90deg, var(--palette-line) 1px, transparent 1px)',
  lines: 'linear-gradient(var(--palette-line) 1px, transparent 1px)',
  plain: undefined,
};

/**
 * Safari's own trackpad pinch. No other engine sends it, and the desktop app is a
 * WKWebView, where the ctrl+wheel of the other engines never arrives.
 */
type SafariGestureEvent = Event & { scale: number; clientX: number; clientY: number };

/** A frame under this width shows the discussions as a sheet over its lower part. */
const SHEET_WIDTH = 560;

/** What the threads of one item hold, for the mark at its corner. */
interface Talk {
  count: number;
  state: CanvasTalkState;
}

/** The mark of each item that has a thread: a saved draft shows before open messages. */
function talksOf(threads: readonly ViewThread[]): ReadonlyMap<string, Talk> {
  const talks = new Map<string, Talk>();
  for (const thread of threads) {
    if (!thread.item_id) continue;
    const hasDraft = thread.draft !== undefined;
    const state: CanvasTalkState = hasDraft ? 'draft' : thread.is_resolved ? 'resolved' : 'open';
    const count = thread.messages.length + (hasDraft && thread.draft !== '' ? 1 : 0);
    const held = talks.get(thread.item_id);
    talks.set(thread.item_id, {
      count: (held?.count ?? 0) + count,
      state:
        held?.state === 'draft' || state === 'draft'
          ? 'draft'
          : held?.state === 'open' || state === 'open'
            ? 'open'
            : 'resolved',
    });
  }
  return talks;
}

/** A point of the screen, from the top left corner of `frame`. */
function inFrame(frame: HTMLElement | null, point: Point): Point {
  const box = frame?.getBoundingClientRect();
  return box ? { x: point.x - box.left, y: point.y - box.top } : point;
}

/**
 * A scale variable in steps of 0.05. Each new value styles the items of the board
 * again, so a pinch changes it only at each step and not at each event.
 */
const scaleStep = (value: number) => String(Math.round(value * 20) / 20);

const unselect = () => document.getSelection()?.removeAllRanges();

/**
 * A mouse press on the board starts a text selection, and a drag that leaves the
 * frame extends it over the page. While the board moves, the page stays unselected.
 */
function holdUnselected(isHeld: boolean) {
  if (isHeld) unselect();
  document[isHeld ? 'addEventListener' : 'removeEventListener']('selectionchange', unselect);
}

/**
 * The items and the arrows at full size. The camera moves the element around this
 * board, so a pan or a zoom draws none of it again. The frames stand under the
 * arrows, the other items over them, and the words of the arrows over everything.
 */
const Board = memo(function Board({
  node,
  layout,
  mark,
  talks,
  talkingId,
  canComment,
  onSelect,
  onTalk,
}: {
  node: LiveNodeOf<'canvas'>;
  layout: CanvasLayout;
  mark: CanvasToneMark;
  talks: ReadonlyMap<string, Talk>;
  /** The item whose discussion is open. */
  talkingId: string | null;
  /** False on a board that a person only reads: an item without a thread has no mark. */
  canComment: boolean;
  onSelect?: (itemId: string) => void;
  /** Absent when a person can neither read nor write a comment. */
  onTalk?: (itemId: string) => void;
}) {
  const cards = new Map(node.cards.map((card) => [card.id, card]));
  const selected = new Set(node.selected_ids);
  const items = (isFrame: boolean) =>
    layout.boxes.map((box) => {
      const card = cards.get(box.id);
      if (!card || (card.kind === 'frame') !== isFrame) return null;
      const after = card.edges
        .filter((edge) => cards.has(edge.from) && edge.line !== 'none')
        .map((edge) => `${cards.get(edge.from)?.title}${edge.label ? ` (${edge.label})` : ''}`)
        .join(', ');
      const talk = talks.get(card.id);
      return (
        <CanvasItem
          key={card.id}
          card={card}
          box={box}
          mark={mark}
          after={after}
          isSelected={selected.has(card.id)}
          onSelect={onSelect}
          talkCount={talk?.count ?? 0}
          talkState={talk?.state}
          isTalkOpen={talkingId === card.id}
          onTalk={talk || canComment ? onTalk : undefined}
        />
      );
    });
  return (
    <>
      {items(true)}
      <CanvasArrows layout={layout} />
      {items(false)}
      <CanvasArrowLabels layout={layout} />
    </>
  );
});

function useCanvasZoom(
  frame: React.RefObject<HTMLDivElement | null>,
  latest: React.RefObject<{ isLocked: boolean; whole: CanvasCamera }>,
  move: (next: CanvasCamera) => void,
  readCamera: () => CanvasCamera,
) {
  const safariPinch = useRef<{ camera: CanvasCamera; scale: number } | null>(null);
  // React listens to the wheel passively, so these listeners are native. A plain
  // wheel stays with the page. A pinch on a trackpad zooms about the pointer.
  useEffect(() => {
    const node = frame.current;
    if (!node) return;
    const overSheet = (event: Event) => (event.target as Element | null)?.closest('[aria-modal="true"][data-canvas-threads]');
    const onWheel = (event: WheelEvent) => {
      if (overSheet(event) || latest.current.isLocked || !(event.ctrlKey || event.metaKey)) return;
      event.preventDefault();
      move(
        canvasZoomedAt(
          readCamera(),
          wheelFactor(event.deltaY, event.deltaMode, event.ctrlKey),
          inFrame(node, { x: event.clientX, y: event.clientY }),
          latest.current.whole.scale,
        ),
      );
    };
    const onGestureStart = (event: SafariGestureEvent) => {
      if (overSheet(event) || latest.current.isLocked) return;
      event.preventDefault();
      safariPinch.current = { camera: readCamera(), scale: event.scale || 1 };
    };
    const onGestureChange = (event: SafariGestureEvent) => {
      const base = safariPinch.current;
      if (!base) return;
      event.preventDefault();
      move(
        canvasZoomedAt(
          base.camera,
          (event.scale || 1) / base.scale,
          inFrame(node, { x: event.clientX, y: event.clientY }),
          latest.current.whole.scale,
        ),
      );
    };
    const onGestureEnd = () => {
      safariPinch.current = null;
    };
    // Two fingers are a pinch of the board and never a scroll of the page.
    const onTouchMove = (event: TouchEvent) => {
      if (!overSheet(event) && !latest.current.isLocked && event.touches.length > 1 && event.cancelable) {
        event.preventDefault();
      }
    };
    const listeners: [string, (event: never) => void][] = [
      ['wheel', onWheel],
      ['gesturestart', onGestureStart],
      ['gesturechange', onGestureChange],
      ['gestureend', onGestureEnd],
      ['touchmove', onTouchMove],
    ];
    for (const [type, listener] of listeners) {
      node.addEventListener(type, listener as EventListener, { passive: false });
    }
    return () => {
      for (const [type, listener] of listeners) {
        node.removeEventListener(type, listener as EventListener);
      }
    };
  }, [frame, latest, move, readCamera]);
  return useCallback(() => { safariPinch.current = null; }, []);
}

/**
 * A live `canvas`: cards and arrows on a board with a camera. The owner points the
 * camera with `zoom` and `focus`. A person who moves the board holds the camera until
 * the owner points it again or the person presses Fit. The threads of the items
 * open in a panel over the board, and with an app a person writes comments there.
 *
 * The camera is written to style and not to state: a pinch that drew React again on
 * each frame stutters on the devices that pinch.
 */
export function LiveCanvas({
  node,
  mark,
  onSelect,
  app,
}: {
  node: LiveNodeOf<'canvas'>;
  /** The mark of a tone, with its word for a screen reader. */
  mark: CanvasToneMark;
  onSelect?: (nodeId: string, itemIds: string[]) => void;
  /** The Save action of an app. Absent, the threads are read only. */
  app?: AppNodeActions;
}) {
  const frame = useRef<HTMLDivElement>(null);
  const world = useRef<HTMLDivElement>(null);
  const readWorld = useCallback(() => world.current, []);
  const label = useRef<HTMLSpanElement>(null);
  const toolbar = useRef<HTMLDivElement>(null);
  const boardComments = useRef<HTMLButtonElement>(null);
  const isGlidingNow = useRef(false);
  const markZoom = useRef<{ scale?: number; timer?: number }>({});
  const camera = useRef<CanvasCamera>({ x: 0, y: 0, scale: 1 });
  const cameraMode = useRef<'owner' | 'manual' | 'fit'>('owner');
  const canGlide = useRef(false);
  const pointers = useRef(new Map<number, Point>());
  const gesture = useRef({ hasMoved: false });
  const [barHeight, setBarHeight] = useState(0);
  const [size, setSize] = useState<Size>({ width: 0, height: 0 });
  const [measures, setMeasures] = useState<ReadonlyMap<string, CanvasMeasure>>(new Map());
  /** The open panel: one item, or the whole board with a null id. */
  const {
    talkOpener, talk, setTalk, isCommenting, setCommenting, isTalkOpen, canComment, talks, hasTalk,
    select, toggleBoardTalk, openTalk,
  } = useBoardDiscussion({ boardComments, frame, app, node, onSelect });

  const flow = canvasFlow(size.width, node.flow);
  const [layoutOf] = useState(keptCanvasLayout);
  const layout = useMemo(
    () => layoutOf(node.cards, measures, flow),
    [layoutOf, node.cards, measures, flow],
  );
  const isLocked = node.is_locked;
  // The board stands in the part of the frame above the bar.
  const hasBar = !isLocked || hasTalk;
  const barRoom = hasBar ? barHeight + BAR_INSET : 0;
  const room = useMemo(
    () => ({ width: size.width, height: Math.max(0, size.height - barRoom) }),
    [size, barRoom],
  );
  const target = useMemo(
    () => canvasTarget(layout, room, node.zoom, node.focus),
    [layout, room, node.zoom, node.focus],
  );
  const whole = useMemo(() => canvasTarget(layout, room, 0, ''), [layout, room]);
  const latest = useRef({ layout, target, whole, room, isLocked });
  useLayoutEffect(() => {
    latest.current = { layout, target, whole, room, isLocked };
  });

  useEffect(() => {
    const mark = markZoom.current;
    return () => window.clearTimeout(mark.timer);
  }, []);

  const isHeld = useCallback(() => {
    if (cameraMode.current === 'manual') return true;
    if (cameraMode.current !== 'fit') return false;
    const { whole, target } = latest.current;
    return whole.x !== target.x || whole.y !== target.y || whole.scale !== target.scale;
  }, []);

  const paint = useCallback((isGliding: boolean, deferMarks = false) => {
    const frameNode = frame.current;
    const worldNode = world.current;
    if (!frameNode || !worldNode) return;
    const { x, y, scale } = camera.current;
    isGlidingNow.current = isGliding;
    const duration = isGliding ? '' : '0ms';
    worldNode.style.transitionDuration = duration;
    worldNode.style.transform = `translate(${x}px, ${y}px) scale(${scale})`;
    let grid = GRID * scale;
    while (grid < GRID / 2) grid *= 2;
    frameNode.style.transitionDuration = duration;
    frameNode.style.backgroundSize = `${grid}px ${grid}px`;
    frameNode.style.backgroundPosition = `${x}px ${y}px`;
    frameNode.dataset.far = String(scale < CANVAS_FAR_ZOOM);
    // A far camera makes each line thin. The arrows grow against the scale, so a
    // line stays near one pixel on the screen.
    frameNode.style.setProperty('--cv-weight', scaleStep(Math.min(2.2, Math.max(1, 0.8 / scale))));
    const held = markZoom.current;
    if (held.scale !== scale) {
      window.clearTimeout(held.timer);
      const apply = () => {
        const mark = scaleStep(Math.min(3, Math.max(1, 1 / scale)));
        frameNode.style.setProperty('--cv-mark', mark);
        frameNode.style.setProperty('--cv-hit', scaleStep(1 / (scale * Number(mark))));
      };
      // These inherited values change styles across the board. Set them once
      // when a wheel or pinch stops, not on each frame of the gesture.
      if (deferMarks) held.timer = window.setTimeout(apply, ZOOM_SETTLE_MS);
      else apply();
      held.scale = scale;
    }
    // A person who holds the camera moves the board with one finger. Before that,
    // one finger scrolls the page, so a board in a long page is not a trap.
    frameNode.style.touchAction =
      latest.current.isLocked ? '' : isHeld() ? 'none' : 'pan-x pan-y';
    if (label.current) label.current.textContent = `${Math.round(scale * 100)}%`;
  }, [isHeld]);

  // The destination can be ahead of the picture during a CSS transition.
  const readCamera = useCallback((): CanvasCamera => {
    const node = world.current;
    if (!isGlidingNow.current || !node) return camera.current;
    const matrix = new DOMMatrixReadOnly(getComputedStyle(node).transform);
    return { x: matrix.e, y: matrix.f, scale: matrix.a };
  }, []);

  /** The person moves the camera and holds it. */
  const move = useCallback(
    (next: CanvasCamera, isGliding = false) => {
      cameraMode.current = 'manual';
      camera.current = next;
      paint(isGliding, !isGliding);
    },
    [paint],
  );

  const zoomBy = (factor?: number) => {
    const { width, height } = latest.current.room;
    const current = readCamera();
    move(canvasZoomedAt(current, factor ?? 1 / current.scale, { x: width / 2, y: height / 2 }, latest.current.whole.scale), true);
  };

  /** The whole board, also when the owner points the camera at one item. */
  const fit = () => {
    cameraMode.current = 'fit';
    camera.current = latest.current.whole;
    paint(true);
  };

  const cancelPinch = useCanvasZoom(frame, latest, move, readCamera);
  // The owner points the camera: with a new `zoom`, `focus` or lock the person's hold ends.
  const pointed = `${node.zoom}:${node.focus}:${isLocked}`;
  const seenPointed = useRef(pointed);
  useLayoutEffect(() => {
    if (seenPointed.current !== pointed) {
      seenPointed.current = pointed;
      cameraMode.current = 'owner';
      const node = frame.current;
      for (const id of pointers.current.keys()) {
        if (node?.hasPointerCapture(id)) node.releasePointerCapture(id);
      }
      pointers.current.clear();
      cancelPinch();
      if (node) delete node.dataset.dragging;
      holdUnselected(false);
    }
    if (cameraMode.current === 'manual') return;
    camera.current = cameraMode.current === 'fit' ? whole : target;
    paint(canGlide.current);
  }, [target, whole, pointed, paint, cancelPinch]);

  // Only a locked board hides clipped items and controls from keyboard navigation.
  // Read the settled camera, not each frame of its transition.
  const markClipped = useCallback(() => {
    if (!latest.current.isLocked || !frame.current || !world.current) return;
    const bounds = frame.current.getBoundingClientRect();
    const clipped = (box: DOMRect) =>
      box.right <= bounds.left || box.bottom <= bounds.top ||
      box.left >= bounds.left + frame.current!.clientWidth || box.top >= bounds.top + frame.current!.clientHeight;
    const cards = world.current.querySelectorAll<HTMLElement>('[data-canvas-card]');
    for (const card of cards) {
      const controls = Array.from(card.querySelectorAll<HTMLElement>('button, a[href], summary, [tabindex]'));
      const hidden = controls.map((control) => clipped(control.getBoundingClientRect()));
      const hideCard = clipped(card.getBoundingClientRect()) && hidden.every(Boolean);
      if (hideCard || hidden.some((isHidden, i) => isHidden && controls[i] === card.ownerDocument.activeElement)) {
        if (card.contains(card.ownerDocument.activeElement) && !card.closest('[inert]')) {
          (boardComments.current ?? frame.current)?.focus({ preventScroll: true });
        }
      }
      card.toggleAttribute('inert', hideCard);
      controls.forEach((control, index) => control.toggleAttribute('inert', !hideCard && hidden[index]));
    }
  }, []);
  useLayoutEffect(() => {
    const board = world.current;
    if (!isLocked || !board) return;
    markClipped();
    return () => board.querySelectorAll('[inert]').forEach((item) => item.removeAttribute('inert'));
  }, [isLocked, target, node.cards, talks, canComment, select, markClipped]);

  useBoardSize({ size, canGlide, frame, setSize, toolbar, setBarHeight, hasBar });

  // The height of an item is the height of its words, so the layout asks the browser.
  // A frame is as high as the layout makes it: only its header has a height of its own.
  // A diagram or a picture gets its height after the first paint, so the bodies are
  // also observed: a body that changes its height measures the board again.
  useCardMeasurements({ readWorld, setMeasures, node, flow });

  const {
    onPointerDown, onPointerUp, onPointerMove, onPointerLeave, onClickCapture, centreCard, onBoardFocus,
  } = useCanvasEvents({
    pointers, gesture, isLocked, isTalkOpen, size, isHeld, readCamera, move, frame, latest, talkOpener,
  });
  const summary = `Canvas, ${node.cards.length} ${node.cards.length === 1 ? 'item' : 'items'}`;
  const glide = 'duration-300 ease-out motion-reduce:transition-none';
  return (
    <div
      ref={frame}
      role="group"
      tabIndex={-1}
      aria-label={node.label || summary}
      data-canvas={node.id}
      data-far="false"
      data-commenting={isCommenting}
      className={`relative max-h-[70vh] w-full select-none overflow-clip border border-edge-strong bg-ink transition-[background-position,background-size] ${glide} ${
        isLocked ? '' : 'cursor-grab'
      }`}
      style={{
        height: canvasFrameHeight(layout, size.width, MAX_HEIGHT - barRoom) + barRoom,
        backgroundImage: PAPER[node.pattern],
      }}
      onPointerDown={onPointerDown}
      onPointerMove={onPointerMove}
      onPointerUp={onPointerUp}
      onPointerCancel={onPointerUp}
      onPointerLeave={onPointerLeave}
      onLostPointerCapture={onPointerUp}
      onClickCapture={onClickCapture}
      onDoubleClick={(event) => centreCard(event.target)}
      onKeyDown={(event) => {
        if (event.defaultPrevented || event.altKey || event.metaKey || event.ctrlKey) return;
        // A keyboard user can centre the focused card without a double click.
        if (event.key === 'Enter' && event.shiftKey && !event.nativeEvent.isComposing && centreCard(event.target)) {
          event.preventDefault();
          event.stopPropagation();
        }
      }}
    >
      <div
        ref={world}
        className={`absolute left-0 top-0 origin-top-left transition-transform ${glide}`}
        style={{ width: layout.width, height: layout.height }}
        onFocusCapture={onBoardFocus}
        onTransitionEnd={(event) => {
          if (event.target === event.currentTarget && event.propertyName === 'transform') {
            isGlidingNow.current = false;
            if (isLocked) markClipped();
          }
        }}
      >
        <Board
          node={node}
          layout={layout}
          mark={mark}
          talks={talks}
          talkingId={talk?.itemId ?? null}
          canComment={canComment}
          onSelect={select}
          onTalk={hasTalk ? openTalk : undefined}
        />
      </div>
      {/* A drag shows its cursor on a cover and not on the frame. The words below
          take the cursor of the frame, so a change there styles each of them again. */}
      {!isLocked && (
        <div aria-hidden="true" className="absolute inset-0 hidden cursor-grabbing [[data-dragging=true]>&]:block" />
      )}
      {talk && (
        <CanvasThreads
          node={node}
          itemId={talk.itemId}
          isSheet={size.width < SHEET_WIDTH}
          bottom={barRoom}
          isComposing={talk.isComposing}
          actions={app}
          onCompose={(isComposing) => setTalk((held) => held && { ...held, isComposing })}
          onOpen={(itemId) => {
            setTalk({ itemId, isComposing: false });
            if (itemId !== null && !isLocked) {
              move(canvasTarget(latest.current.layout, latest.current.room, camera.current.scale, itemId), true);
            }
          }}
          onClose={() => setTalk(null)}
        />
      )}
      {hasBar && (
        <CanvasToolbar {...{
          toolbar, hasTalk, node, boardComments, isTalkOpen, toggleBoardTalk, canComment, isCommenting,
          setCommenting, isLocked, zoomBy, label, fit,
        }} />
      )}
    </div>
  );
}

function useCardMeasurements({ readWorld, setMeasures, node, flow }: {
  readWorld: () => HTMLDivElement | null;
  setMeasures: React.Dispatch<React.SetStateAction<ReadonlyMap<string, CanvasMeasure>>>;
  node: LiveNodeOf<'canvas'>;
  flow: ReturnType<typeof canvasFlow>;
}) {
  const sizes = useRef<((bodies: Set<HTMLElement>) => void) | null>(null);
  const measureCards = useCallback(() => {
    const cards = readWorld()?.querySelectorAll<HTMLElement>('[data-canvas-card]') ?? [];
    const bodies = new Set<HTMLElement>();
    const next = new Map<string, CanvasMeasure>();
    for (const card of cards) {
      const body =
        card.dataset.canvasKind === 'frame'
          ? card.querySelector<HTMLElement>('[data-canvas-head]')
          : card;
      if (body) bodies.add(body);
      const caption = card.parentElement?.querySelector<HTMLElement>(':scope > [data-canvas-caption]');
      if (!body || body.offsetHeight <= 0) continue;
      next.set(card.dataset.canvasCard ?? '', {
        height: body.offsetHeight,
        ...(caption ? { caption: caption.offsetHeight } : {}),
      });
    }
    sizes.current?.(bodies);
    setMeasures((held) => {
      const isSame =
        next.size === held.size &&
        [...next].every(([id, { height, caption }]) => {
          const one = held.get(id);
          return one?.height === height && one.caption === caption;
        });
      return isSame ? held : next;
    });
  }, [readWorld, setMeasures]);
  useLayoutEffect(() => {
    if (typeof ResizeObserver === 'undefined') return;
    const observer = new ResizeObserver(() => measureCards());
    let watched = new Set<HTMLElement>();
    sizes.current = (bodies) => {
      for (const body of watched) if (!bodies.has(body)) observer.unobserve(body);
      for (const body of bodies) if (!watched.has(body)) observer.observe(body);
      watched = bodies;
    };
    return () => {
      observer.disconnect();
      sizes.current = null;
    };
  }, [measureCards]);
  useLayoutEffect(measureCards, [measureCards, node.cards, flow]);
  useEffect(() => () => holdUnselected(false), []);

  useEffect(() => {
    let isMounted = true;
    document.fonts?.ready.then(() => isMounted && measureCards());
    return () => {
      isMounted = false;
    };
  }, [measureCards]);
}

function useCanvasEvents({ pointers, gesture, isLocked, isTalkOpen, size, isHeld, readCamera, move, frame, latest, talkOpener }: {
  pointers: React.RefObject<Map<number, Point>>;
  gesture: React.RefObject<{ hasMoved: boolean; }>;
  isLocked: boolean;
  isTalkOpen: boolean;
  size: Size;
  isHeld: () => boolean;
  readCamera: () => CanvasCamera;
  move: (next: CanvasCamera, isGliding?: boolean) => void;
  frame: React.RefObject<HTMLDivElement | null>;
  latest: React.RefObject<{ layout: CanvasLayout; target: CanvasCamera; whole: CanvasCamera; room: { width: number; height: number; }; isLocked: boolean; }>;
  talkOpener: React.RefObject<HTMLElement | null>;
}) {
  function onPointerDown(event: ReactPointerEvent<HTMLDivElement>) {
    const held = pointers.current;
    if (held.size === 0) gesture.current.hasMoved = false;
    if (isLocked || (isTalkOpen && size.width < SHEET_WIDTH) || (event.pointerType === 'mouse' && event.button !== 0)) return;
    // A press on the camera bar or on a player is not a move of the board.
    if ((event.target as Element).closest('[data-canvas-bar], [data-canvas-control]')) return;
    if (held.size < 2) held.set(event.pointerId, { x: event.clientX, y: event.clientY });
  }

  function onPointerUp(event: ReactPointerEvent<HTMLDivElement>) {
    if (pointers.current.delete(event.pointerId) && pointers.current.size === 0) {
      delete event.currentTarget.dataset.dragging;
      holdUnselected(false);
    }
  }

  function onPointerMove(event: ReactPointerEvent<HTMLDivElement>) {
    const held = pointers.current;
    const from = held.get(event.pointerId);
    if (!from) return;
    if (isLocked || (event.pointerType === 'mouse' && (event.buttons & 1) === 0)) {
      onPointerUp(event);
      return;
    }
    const point = { x: event.clientX, y: event.clientY };
    const state = gesture.current;
    if (pointers.current.size === 1) {
      // One finger moves the board only for a person who holds the camera.
      if (event.pointerType === 'touch' && !isHeld()) return;
      if (!state.hasMoved) {
        if (distance(from, point) < DRAG_START) return;
        state.hasMoved = true;
        event.currentTarget.setPointerCapture(event.pointerId);
        event.currentTarget.dataset.dragging = 'true';
        holdUnselected(true);
      }
      held.set(event.pointerId, point);
      const { x, y, scale } = readCamera();
      move({ x: x + point.x - from.x, y: y + point.y - from.y, scale });
      return;
    }
    const other = [...held.entries()].find(([id]) => id !== event.pointerId)?.[1];
    if (!other || (from.x === point.x && from.y === point.y)) return;
    held.set(event.pointerId, point);
    const oldMid = midpoint(from, other);
    const newMid = midpoint(point, other);
    const factor = Math.max(1, distance(point, other)) / Math.max(1, distance(from, other));
    const next = canvasZoomedAt(readCamera(), factor, inFrame(frame.current, oldMid), latest.current.whole.scale);
    move({ ...next, x: next.x + newMid.x - oldMid.x, y: next.y + newMid.y - oldMid.y });
    state.hasMoved = true;
  }

  function onPointerLeave(event: ReactPointerEvent<HTMLDivElement>) {
    if (!event.currentTarget.hasPointerCapture(event.pointerId)) onPointerUp(event);
  }

  /** The click that ends a drag belongs to the drag and not to the card under it. */
  function onClickCapture(event: ReactMouseEvent<HTMLDivElement>) {
    if (gesture.current.hasMoved) {
      gesture.current.hasMoved = false;
      if (event.detail > 0) {
        event.preventDefault();
        event.stopPropagation();
        return;
      }
    }
    const mark = (event.target as Element).closest<HTMLElement>('[data-canvas-talk]');
    if (mark) talkOpener.current = mark;
  }

  function centreCard(target: EventTarget) {
    if (isLocked || (isTalkOpen && size.width < SHEET_WIDTH)) return false;
    const card = (target as Element).closest<HTMLElement>('[data-canvas-card]');
    const id = card?.dataset.canvasCard;
    if (!id) return false;
    move(canvasTarget(latest.current.layout, latest.current.room, 1, id), true);
    return true;
  }

  function onBoardFocus(event: ReactFocusEvent<HTMLDivElement>) {
    const control = event.target;
    if (isLocked || !control.matches(':focus-visible') || !control.closest('[data-canvas-card]')) return;
    // Use the focused control: a frame can be much taller than the viewport.
    const box = control.getBoundingClientRect();
    const { x, y } = inFrame(frame.current, { x: box.left, y: box.top });
    const { width, height } = latest.current.room;
    const shift = (start: number, length: number, room: number) => {
      const pad = 4;
      if (length >= room - 2 * pad || start < pad) return pad - start;
      return Math.min(0, room - pad - start - length);
    };
    const dx = shift(x, box.width, width);
    const dy = shift(y, box.height, height);
    if (dx || dy) {
      const current = readCamera();
      move({ ...current, x: current.x + dx, y: current.y + dy }, true);
    }
  }

  return { onPointerDown, onPointerUp, onPointerMove, onPointerLeave, onClickCapture, centreCard, onBoardFocus };
}

function useBoardSize({ size, canGlide, frame, setSize, toolbar, setBarHeight, hasBar }: {
  size: Size;
  canGlide: React.RefObject<boolean>;
  frame: React.RefObject<HTMLDivElement | null>;
  setSize: React.Dispatch<React.SetStateAction<Size>>;
  toolbar: React.RefObject<HTMLDivElement | null>;
  setBarHeight: React.Dispatch<React.SetStateAction<number>>;
  hasBar: boolean;
}) {
  // The first picture stands at once. Each later move of the owner glides.
  const isSized = size.width > 0;
  useEffect(() => {
    if (!isSized) return;
    const frameId = requestAnimationFrame(() => {
      canGlide.current = true;
    });
    return () => cancelAnimationFrame(frameId);
  }, [isSized, canGlide]);

  useLayoutEffect(() => {
    const node = frame.current;
    if (!node) return;
    const measure = () =>
      setSize((held) =>
        held.width === node.clientWidth && held.height === node.clientHeight
          ? held
          : { width: node.clientWidth, height: node.clientHeight },
      );
    measure();
    if (typeof ResizeObserver === 'undefined') return;
    const observer = new ResizeObserver(measure);
    observer.observe(node);
    return () => observer.disconnect();
  }, [frame, setSize]);

  useLayoutEffect(() => {
    const node = toolbar.current;
    if (!node) return;
    const measure = () => setBarHeight(node.offsetHeight);
    measure();
    if (typeof ResizeObserver === 'undefined') return;
    const observer = new ResizeObserver(measure);
    observer.observe(node);
    return () => observer.disconnect();
  }, [hasBar, toolbar, setBarHeight]);
}

function CanvasToolbar({
  toolbar, hasTalk, node, boardComments, isTalkOpen, toggleBoardTalk, canComment, isCommenting,
  setCommenting, isLocked, zoomBy, label, fit,
}: {
  toolbar: React.RefObject<HTMLDivElement | null>;
  hasTalk: boolean;
  node: LiveNodeOf<'canvas'>;
  boardComments: React.RefObject<HTMLButtonElement | null>;
  isTalkOpen: boolean;
  toggleBoardTalk: (button: HTMLElement) => void;
  canComment: boolean;
  isCommenting: boolean;
  setCommenting: React.Dispatch<React.SetStateAction<boolean>>;
  isLocked: boolean;
  zoomBy: (factor?: number) => void;
  label: React.RefObject<HTMLSpanElement | null>;
  fit: () => void;
}) {
  return (
    <div
      ref={toolbar}
      data-canvas-bar=""
      className="pointer-events-none absolute inset-x-2 bottom-2 flex flex-wrap justify-between gap-(--layout-xs)"
    >
      {hasTalk && (
        <div
          role="group"
          aria-label="Canvas comments"
          className="pointer-events-auto flex max-w-full flex-wrap items-center border border-dialog-edge bg-ink shadow-float"
        >
          <Button
            variant="link"
            size="sm"
            className="min-h-(--height-sm) type-compact-control inline-flex min-w-11 items-center justify-center gap-(--layout-compact) figures-table"
            aria-label={`Comments, ${node.threads.length} ${node.threads.length === 1 ? 'thread' : 'threads'}`}
            title="Comments"
            ref={boardComments}
            aria-expanded={isTalkOpen}
            onClick={(event) => toggleBoardTalk(event.currentTarget)}
          >
            <AppIcon name="chat" className="size-(--icon-mark)" />
            {node.threads.length}
          </Button>
          {canComment && (
            <Button
              variant="link"
              size="sm"
              className="min-h-(--height-sm) type-compact-control inline-flex min-w-11 items-center justify-center gap-(--layout-compact)"
              aria-label="Comment on items"
              title="Show the comment control on each item"
              aria-pressed={isCommenting}
              onClick={() => setCommenting((held) => !held)}
            >
              <PlusIcon className="size-(--icon-mark)" />
              Comment
            </Button>
          )}
        </div>
      )}
      {!isLocked && (
        <div
          role="group"
          aria-label="Canvas camera"
          className="pointer-events-auto ml-auto flex max-w-full flex-wrap items-center icon-row border border-dialog-edge pl-(--layout-icon-gap) bg-ink shadow-float"
        >
          <Button size="icon" variant="outline" aria-label="Zoom out" title="Zoom out" onClick={() => zoomBy(1 / ZOOM_STEP)}>
            <MinusIcon className="size-(--icon-action)" />
          </Button>
          <Button
            variant="link"
            size="sm"
            className="min-h-(--height-sm) type-compact-control min-w-8 px-0 sm:px-0 figures-table"
            style={{ color: 'var(--palette-fg)' }}
            aria-label="Full size"
            title="Full size"
            onClick={() => zoomBy()}
          >
            <span ref={label}>100%</span>
          </Button>
          <Button size="icon" variant="outline" aria-label="Zoom in" title="Zoom in" onClick={() => zoomBy(ZOOM_STEP)}>
            <PlusIcon className="size-(--icon-action)" />
          </Button>
          <Button
            variant="link"
            size="sm"
            className="min-h-(--height-sm) type-compact-control min-w-11 px-0 sm:px-0"
            style={{ color: 'var(--palette-fg)' }}
            aria-label="Fit the board"
            title="Fit the board"
            onClick={fit}
          >
            Fit
          </Button>
        </div>
      )}
    </div>
  );
}

function useBoardDiscussion({ boardComments, frame, app, node, onSelect }: {
  boardComments: React.RefObject<HTMLButtonElement | null>;
  frame: React.RefObject<HTMLDivElement | null>;
  app: AppNodeActions | undefined;
  node: LiveNodeOf<'canvas'>;
  onSelect: ((nodeId: string, itemIds: string[]) => void) | undefined;
}) {
  const talkOpener = useRef<HTMLElement | null>(null);
  const [talk, setTalk] = useState<{ itemId: string | null; isComposing: boolean } | null>(null);
  /** The person adds comments: each item shows the control that starts one. */
  const [isCommenting, setCommenting] = useState(false);
  const isTalkOpen = talk !== null;
  useLayoutEffect(() => {
    if (isTalkOpen || !talkOpener.current) return;
    const opener = talkOpener.current;
    talkOpener.current = null;
    const target = opener.isConnected && !opener.closest('[inert]') ? opener : boardComments.current ?? frame.current;
    target?.focus({ preventScroll: true });
  }, [isTalkOpen, talkOpener, boardComments, frame]);

  const canComment = Boolean(app) && !app?.isReadOnly;
  const talks = useMemo(() => talksOf(node.threads), [node.threads]);
  const hasTalk = canComment || node.threads.length > 0;
  const nodeId = node.id;
  const isSelectable = node.is_selectable && Boolean(onSelect);
  const select = useMemo(
    () => (isSelectable ? (itemId: string) => onSelect?.(nodeId, [itemId]) : undefined),
    [isSelectable, onSelect, nodeId],
  );
  const toggleBoardTalk = (button: HTMLElement) => {
    if (isTalkOpen) setTalk(null);
    else {
      talkOpener.current = button;
      setTalk({ itemId: null, isComposing: false });
    }
  };
  const openTalk = useCallback(
    (itemId: string) => {
      setTalk({ itemId, isComposing: canComment && !talks.has(itemId) });
      setCommenting(false);
    },
    [canComment, talks],
  );
  return {
    talkOpener, talk, setTalk, isCommenting, setCommenting, isTalkOpen, canComment, talks, hasTalk,
    select, toggleBoardTalk, openTalk,
  };
}
