import { useEffect, useRef, type PointerEvent } from 'react';

const HOLD_MS = 500;

/**
 * A finger that rests on a button runs `onHold`, and the lift after it does not press.
 * Leaving the button, or a cancelled gesture, stops the wait. A mouse only clicks.
 */
export function useHoldPress(onPress: () => void, onHold?: () => void) {
  const held = useRef(false);
  const stop = useRef<() => void>(() => undefined);
  useEffect(() => () => stop.current(), []);

  return {
    onPointerDown: (event: PointerEvent<HTMLButtonElement>) => {
      stop.current();
      held.current = false;
      if (!onHold || event.button !== 0 || event.pointerType === 'mouse') return;
      const box = event.currentTarget.getBoundingClientRect();
      const timer = setTimeout(() => {
        held.current = true;
        onHold();
      }, HOLD_MS);
      const move = ({ clientX, clientY }: globalThis.PointerEvent) => {
        if (clientX < box.left || clientX > box.right || clientY < box.top || clientY > box.bottom) clearTimeout(timer);
      };
      const end = () => {
        stop.current();
        // The press handler of the button has already run.
        held.current = false;
      };
      stop.current = () => {
        clearTimeout(timer);
        window.removeEventListener('pointermove', move);
        window.removeEventListener('pointerup', end);
        window.removeEventListener('pointercancel', end);
      };
      window.addEventListener('pointermove', move);
      window.addEventListener('pointerup', end);
      window.addEventListener('pointercancel', end);
    },
    onClick: () => {
      if (!held.current) onPress();
      held.current = false;
    },
  };
}
