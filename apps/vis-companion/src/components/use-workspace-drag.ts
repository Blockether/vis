import { useRef, useState, type PointerEvent } from 'react';
import type { Edge, Group, Tab } from '../lib/workspace';

type Target = { group: Group; edge?: Edge; before?: string };

function hit(event: PointerEvent, groups: Group[]): Target | null {
  const element = document.elementFromPoint(event.clientX, event.clientY);
  const pane = element?.closest<HTMLElement>('[data-workspace-group]');
  const group = groups.find(item => item.id === pane?.dataset.workspaceGroup);
  if (!pane || !group) return null;
  const header = pane.querySelector('header');
  if (header && element && header.contains(element)) {
    const button = element.closest('[role=tab]');
    const index = Array.from(header.querySelectorAll('[role=tab]')).findIndex(item => item === button);
    if (!button || index < 0) return { group };
    const rect = button.getBoundingClientRect();
    const after = rect.width && event.clientX > rect.left + rect.width / 2;
    return { group, before: group.tabs[index + (after ? 1 : 0)]?.id };
  }
  const rect = pane.getBoundingClientRect();
  const top = header?.getBoundingClientRect().bottom ?? rect.top;
  const x = (event.clientX - rect.left) / rect.width;
  const y = (event.clientY - top) / (rect.bottom - top);
  return { group, edge: x < 0.22 ? 'left' : x > 0.78 ? 'right' : y < 0.22 ? 'top' : y > 0.78 ? 'bottom' : undefined };
}

export function useWorkspaceDrag(groups: Group[], place: (tab: Tab, group: Group, edge?: Edge, before?: string) => void) {
  const start = useRef<{ x: number; y: number; id: number; moving: boolean } | null>(null);
  const [moving, setMoving] = useState(false);
  const [preview, setPreview] = useState<Target | null>(null);
  const suppress = useRef(false);

  function cancel() {
    start.current = null;
    setMoving(false);
    setPreview(null);
  }

  function handlers(tab: Tab) {
    return {
      onPointerDown(event: PointerEvent<HTMLButtonElement>) {
        suppress.current = false;
        if (event.button !== 0) return;
        event.currentTarget.setPointerCapture?.(event.pointerId);
        start.current = { x: event.clientX, y: event.clientY, id: event.pointerId, moving: false };
      },
      onPointerMove(event: PointerEvent) {
        const origin = start.current;
        if (!origin || origin.id !== event.pointerId) return;
        if (!origin.moving && Math.hypot(event.clientX - origin.x, event.clientY - origin.y) < 5) return;
        origin.moving = true;
        setMoving(true);
        setPreview(hit(event, groups));
      },
      onPointerUp(event: PointerEvent) {
        const origin = start.current;
        if (!origin || origin.id !== event.pointerId) return;
        cancel();
        if (!origin.moving) return;
        suppress.current = true;
        const target = hit(event, groups);
        if (target) place(tab, target.group, target.edge, target.before);
      },
      onClickCapture(event: React.MouseEvent) {
        if (suppress.current && event.detail) event.stopPropagation();
        suppress.current = false;
      },
      onLostPointerCapture: cancel,
      onPointerCancel: cancel,
    };
  }
  return { moving, preview, handlers };
}
