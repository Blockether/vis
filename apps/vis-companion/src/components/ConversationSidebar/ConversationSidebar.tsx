import { useLayoutEffect, useRef, type ReactNode, type RefObject } from 'react';
import { EDGE_EASING, EDGE_PARALLAX, EDGE_SETTLE_MS } from '@/lib/edge-back';
import { cn } from '@/lib/utils';

export function ConversationSidebar({ under, label, children, overlay, onEscape }: {
  overlay?: boolean;
  onEscape?: () => void;
  under?: RefObject<HTMLElement | null>;
  label: string;
  children: ReactNode;
}) {
  const pane = useRef<HTMLElement>(null);
  useLayoutEffect(() => {
    if (!under || window.matchMedia?.('(prefers-reduced-motion: reduce)').matches) return;
    const timing = { duration: EDGE_SETTLE_MS, easing: EDGE_EASING };
    const slide = pane.current?.animate?.([{ transform: 'translateX(100%)' }, { transform: 'none' }], timing);
    const retreat = under.current?.animate?.([
      { transform: 'none' }, { transform: `translateX(-${EDGE_PARALLAX * 100}%)` },
    ], timing);
    return () => {
      slide?.cancel();
      retreat?.cancel();
    };
  }, [under]);
  return (
    <aside ref={pane} aria-label={label} onKeyDown={event => {
      if (onEscape && event.key === 'Escape' && !event.defaultPrevented && !event.nativeEvent.isComposing) {
        event.preventDefault();
        event.stopPropagation();
        onEscape();
      }
    }} className={cn(
      'session-sidebar flex h-full min-h-0 min-w-0 flex-col bg-panel text-fg',
      under || overlay ? 'absolute inset-0 z-30' : 'relative',
    )}>
      {children}
    </aside>
  );
}
