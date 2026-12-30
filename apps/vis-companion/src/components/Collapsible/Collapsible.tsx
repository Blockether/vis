import { iconSize } from '@/lib/ui/classes';
import { Slottable } from '@radix-ui/react-slot';
import {
  forwardRef,
  useCallback,
  useEffect,
  useImperativeHandle,
  useLayoutEffect,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type HTMLAttributes,
  type ReactNode,
} from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from '@/components/Button/Button';
import { ChevronIcon } from '@/components/Icons/Icons';
import { collapsibleTriggerVariants } from './collapsible-variants';

// Only the button state changes. Keep the SVG and its path out of toggle renders.
const chevronClass = `${iconSize.mark} shrink-0 [[aria-expanded=true]>&>path]:rotate-90`;
const leadingChevron = <ChevronIcon className={`${chevronClass} opacity-(--secondary-opacity)`} />;
const trailingMark = <ChevronIcon className={chevronClass} />;

/**
 * The transcript uses `data-disclosure-toggle` to hold scroll position when a row opens.
 * Execution and thinking put the chevron after the name and before the tally.
 * A caption opens from its own words. The other triggers fill the row.
 * Put small operation rows in an isolated container so the extra touch area
 * stays behind visible controls.
 */
export const CollapsibleTrigger = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  open: boolean;
  onOpenChange?: (open: boolean) => void;
  variant?: 'step' | 'thinking' | 'muted' | 'caption' | 'branch' | 'chronology' | 'execution';
  size?: 'default' | 'sm' | 'lg';
  /** Keep the chevron on the leading edge and the target flush on the trailing edge. */
  bleed?: boolean;
  /** Put the chevron after the label. */
  inlineChevron?: boolean;
  /** The label alone opens the body. */
  hidesChevron?: boolean;
  /** Align the label with rows that start with a 12px mark and 8px gap. */
  alignsWithMarks?: boolean;
  /** Metadata after the chevron. */
  tally?: ReactNode;
}>(function CollapsibleTrigger({
  asChild = false,
  open,
  onOpenChange,
  variant = 'muted',
  size,
  bleed,
  inlineChevron = false,
  hidesChevron = false,
  alignsWithMarks,
  tally,
  className,
  children,
  disabled,
  onClick,
  ...props
}, ref) {
  const trailingChevron = inlineChevron || variant === 'execution' || variant === 'thinking';
  return (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      data-slot="collapsible-trigger"
      data-disclosure-toggle
      aria-expanded={open}
      disabled={disabled}
      className={cn(collapsibleTriggerVariants({ variant, size, bleed, alignsWithMarks }), className)}
      onClick={(event) => {
        onClick?.(event);
        if (!event.defaultPrevented && !disabled) onOpenChange?.(!open);
      }}
      {...props}
    >
      {!hidesChevron && !trailingChevron && leadingChevron}
      {asChild ? <Slottable>{children}</Slottable> : children}
      {!hidesChevron && trailingChevron && trailingMark}
      {tally}
    </ButtonBase>
  );
});
CollapsibleTrigger.displayName = 'CollapsibleTrigger';

/**
 * The content mounts when it opens and leaves when the close animation ends.
 * It is inert during close. Kept content hides at once. This keeps a sign-in
 * running when a machine goes offline. The open callback runs after the motion.
 * A resize during opening or the settle window starts from the visible height.
 * Later growth, such as streamed output, appears at once.
 *
 * A body that grows up stands above a box fixed to the bottom of the window. The space under it is
 * not its limit, so the whole height moves.
 *
 * An instant body has no motion. Inside a long transcript each frame of a slide lays out and
 * paints all rows below it, and the reader waited 200 ms for a step.
 */
const FOLD_MS = 200;

const FOLD_EASE = 'cubic-bezier(0.22,0.61,0.36,1)';

const FOLD_SETTLE_MS = 1000;

export const CollapsibleContent = forwardRef<HTMLDivElement, Omit<HTMLAttributes<HTMLDivElement>, 'children'> & {
  open: boolean;
  isKept?: boolean;
  isInstant?: boolean;
  /** Clip at the edges of the text column, not at its text, so that a band can reach them. */
  isBleeding?: boolean;
  growsUp?: boolean;
  onOpened?: () => void;
  /** A function renders only while the body is mounted. */
  children: ReactNode | (() => ReactNode);
}>(function CollapsibleContent({ open, isKept = false, isInstant = false, isBleeding = false, growsUp = false, className = '', onOpened, children, ...props }, forwardedRef) {
  const ref = useRef<HTMLDivElement>(null);
  useImperativeHandle(forwardedRef, () => ref.current as HTMLDivElement, []);
  const bodyRef = useRef<HTMLDivElement>(null);
  const motion = useRef<Animation | null>(null);
  const wasOpen = useRef(open);
  const openingHeight = useRef<number | undefined>(undefined);
  const [isMounted, setMounted] = useState(open);
  if (open && !isMounted) setMounted(true);
  // The latest callback, so a new one each render does not restart the motion or its window.
  const opened = useRef(onOpened);
  useLayoutEffect(() => {
    opened.current = onOpened;
  });
  // Moves the fold from the height on screen to `to`, and ends where the layout says.
  const move = useCallback((start: number, end: number, isOpening: boolean) => {
    const fold = ref.current;
    motion.current?.cancel();
    motion.current = null;
    if (!fold || typeof fold.animate !== 'function') return false;
    // Only the part on screen moves. A tall body under the window edge snaps there unseen,
    // so its visible rows take the whole motion instead of one frame.
    const seen = growsUp ? Infinity : Math.max(0, (fold.ownerDocument.defaultView?.innerHeight ?? Infinity) - fold.getBoundingClientRect().top);
    const from = Math.min(start, seen);
    const to = Math.min(end, seen);
    if (Math.abs(to - from) < 1) return false;
    if (fold.ownerDocument.defaultView?.matchMedia?.('(prefers-reduced-motion: reduce)').matches) return false;
    const animation = fold.animate([{ blockSize: `${from}px` }, { blockSize: `${to}px` }], {
      duration: FOLD_MS,
      easing: FOLD_EASE,
      // Hold zero until React removes the body and applies h-0.
      fill: isOpening ? 'none' : 'forwards',
    });
    motion.current = animation;
    animation.addEventListener('finish', () => {
      if (motion.current !== animation) return;
      if (isOpening) {
        motion.current = null;
        opened.current?.();
      } else setMounted(false);
    }, { once: true });
    return true;
  }, [growsUp]);
  useLayoutEffect(() => {
    const fold = ref.current;
    const body = bodyRef.current;
    if (!fold || !body || wasOpen.current === open) return;
    wasOpen.current = open;
    const full = body.getBoundingClientRect().height;
    openingHeight.current = open ? full : undefined;
    // A running motion holds the height on screen; without one, the fold was at rest.
    const from = motion.current ? fold.getBoundingClientRect().height : open ? 0 : full;
    if (isInstant || !move(from, open ? full : 0, open)) {
      if (open) opened.current?.();
      else setMounted(false);
    }
  }, [open, move, isInstant]);
  useEffect(() => {
    const fold = ref.current;
    const body = bodyRef.current;
    if (isInstant || !open || !fold || !body || typeof ResizeObserver === 'undefined') return;
    const openedAt = performance.now();
    // A group mounted open has no transition. Its first resize report supplies the baseline.
    let height = openingHeight.current;
    // Changing the fold during delivery resizes an already measured transcript row.
    // Read the latest target once per frame, before the next layout.
    let frame: number | undefined;
    const retarget = () => {
      frame = undefined;
      if (height === undefined || fold.inert || !fold.isConnected) return;
      const from = fold.getBoundingClientRect().height;
      if (Math.abs(height - from) < 1 && !motion.current) return;
      const wasMoving = !!motion.current;
      if (!move(from, height, true) && wasMoving) opened.current?.();
    };
    const observer = new ResizeObserver(([entry]) => {
      const next = entry.borderBoxSize?.[0]?.blockSize ?? body.getBoundingClientRect().height;
      const isSettling = performance.now() - openedAt < FOLD_SETTLE_MS;
      if (height !== undefined && Math.abs(next - height) >= 1 && (motion.current || (isSettling && next > height))) {
        if (frame === undefined) frame = requestAnimationFrame(retarget);
      }
      height = next;
    });
    observer.observe(body, { box: 'border-box' });
    return () => {
      observer.disconnect();
      if (frame !== undefined) cancelAnimationFrame(frame);
    };
  }, [open, move, isInstant]);
  useLayoutEffect(() => {
    if (!isMounted) {
      motion.current?.cancel();
      motion.current = null;
    }
  }, [isMounted]);
  const isShown = isMounted || isKept;
  return (
    <div
      ref={ref}
      data-slot="collapsible-content"
      aria-hidden={!open}
      inert={!open}
      hidden={!open && isKept}
      // Clipping lets sticky headings use the page scroller.
      // Measuring the body with h-0 already applied would briefly expand
      // the transcript to its final height and clamp its scroll position.
      className={cn('overflow-clip', isBleeding && 'bleed', !isMounted && 'h-0')}
      {...props}
    >
      <div ref={bodyRef} className={className}>{isShown && (typeof children === 'function' ? children() : children)}</div>
    </div>
  );
});
CollapsibleContent.displayName = 'CollapsibleContent';
