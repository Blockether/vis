import { useId, useLayoutEffect, useRef, useState, type ReactElement, type ReactNode } from 'react';
import { ButtonBase } from '@/components/Button/Button';
import { Popover, PopoverContent } from '@/components/Popover/Popover';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';

/** Hover previews the missing details. A press keeps them open without blocking the transcript. */
export function TranscriptDetails({ label, trigger, children }: {
  label: string;
  trigger: ReactElement;
  children: ReactNode;
}) {
  const [mode, setMode] = useState<'hover' | 'pinned' | null>(null);
  const [at, setAt] = useState<MenuPosition | null>(null);
  const id = useId();
  const button = useRef<HTMLButtonElement>(null);
  const panel = useRef<HTMLDivElement>(null);
  const timer = useRef<number | undefined>(undefined);
  const cancel = () => window.clearTimeout(timer.current);
  const close = () => {
    cancel();
    setMode(null);
  };
  // Give the pointer time to cross the gap between the button and the panel.
  const leave = () => {
    cancel();
    if (mode === 'hover') timer.current = window.setTimeout(close, 150);
  };
  useLayoutEffect(() => {
    if (!mode || !button.current || !panel.current) return;
    const anchor = button.current;
    const box = panel.current;
    let bounds: DOMRect;
    const place = () => {
      bounds = anchor.getBoundingClientRect();
      setAt(menuPosition(bounds, box.offsetWidth, undefined, box.scrollHeight));
    };
    const scroll = () => {
      // Scroll anchoring can adjust the transcript without moving the pressed button.
      const { top, left } = anchor.getBoundingClientRect();
      if (top !== bounds.top || left !== bounds.left) close();
    };
    const outside = (event: Event) => {
      if (event.target instanceof Node && !box.contains(event.target) && !anchor.contains(event.target)) close();
    };
    const escape = (event: KeyboardEvent) => {
      if (event.key === 'Escape') close();
    };
    place();
    const observer = typeof ResizeObserver === 'undefined' ? null : new ResizeObserver(place);
    observer?.observe(box);
    window.addEventListener('resize', place);
    window.addEventListener('scroll', scroll, true);
    window.addEventListener('pointerdown', outside, true);
    window.addEventListener('focusin', outside);
    window.addEventListener('keydown', escape);
    window.addEventListener('blur', close);
    return () => {
      cancel();
      observer?.disconnect();
      window.removeEventListener('resize', place);
      window.removeEventListener('scroll', scroll, true);
      window.removeEventListener('pointerdown', outside, true);
      window.removeEventListener('focusin', outside);
      window.removeEventListener('keydown', escape);
      window.removeEventListener('blur', close);
    };
  }, [mode]);
  return <>
    <ButtonBase asChild ref={button} aria-label={label} aria-haspopup="dialog" aria-expanded={!!mode}
      aria-controls={mode ? id : undefined} aria-describedby={mode ? id : undefined}
      onPointerEnter={event => {
        cancel();
        if (event.pointerType === 'mouse' && !event.buttons && !mode) setMode('hover');
      }}
      onPointerLeave={leave}
      onClick={() => { cancel(); setMode(mode === 'pinned' ? null : 'pinned'); }}
    >
      {trigger}
    </ButtonBase>
    {mode && (
      <Popover open onOpenChange={open => { if (!open) close(); }}>
        <PopoverContent
          ref={panel} id={id} size="menu" label={label} at={at} passive
          onPointerEnter={cancel} onPointerLeave={leave}
          className="w-max overflow-y-auto px-(--layout-compact) py-(--layout-hairline) face-app type-trace-caption rhythm-row text-footer-muted"
        >
          {children}
        </PopoverContent>
      </Popover>
    )}
  </>;
}
