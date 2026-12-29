import { useEffect, useRef, type MouseEvent, type PointerEvent } from 'react';

/**
 * A TAP IS THE PRESS, because iOS does not always finish one as a `click`.
 *
 * WKWebView turns a touch into a click through its own synthetic-click path,
 * and that path can decide the tap was a hover and dispatch none — reported as
 * "in a new session the send does nothing; tap the top so the keyboard hides,
 * tap send again and it works". The composer stood above the keyboard the whole
 * time and the button flashed under the finger, so the touch reached this
 * control and only the click was missing. Pointer events are raised from the
 * touch itself, so the press is read there and the click that may or may not
 * follow the SAME gesture is swallowed. A mouse and a keyboard still arrive as
 * a click; a finger that slid off the control still releases nothing, which is
 * exactly what a click would have done.
 */
/** The longest wait for the click that echoes a press read on release. */
const TAP_ECHO_MS = 1000;

/** A thumb rolls this far as it lifts. Past the edge of a control, that is still a tap. */
const TAP_ROLL_PX = 10;

// A touch can remove the button before the browser hits the page again for
// click. WebKit reports that click as a mouse click on the newly exposed row.
function guardTouchClick({ currentTarget, clientX, clientY }: PointerEvent<HTMLButtonElement>) {
  const page = currentTarget.ownerDocument;
  const controller = new AbortController();
  const options = { capture: true, signal: controller.signal };
  const timer = setTimeout(() => controller.abort(), TAP_ECHO_MS);
  const finish = () => {
    clearTimeout(timer);
    controller.abort();
  };
  page.addEventListener('pointerdown', finish, options);
  page.addEventListener('click', (click) => {
    if (!click.detail) return;
    finish();
    if (click.composedPath().includes(currentTarget)) return;
    // Touch coordinates can be fractional while click coordinates are rounded.
    if (Math.abs(click.clientX - clientX) > 1 || Math.abs(click.clientY - clientY) > 1) return;
    click.preventDefault();
    click.stopImmediatePropagation();
  }, options);
}

export function useTapPress(
  onPress: ((event: MouseEvent<HTMLButtonElement>) => void) | undefined,
  isDisabled: boolean,
  onPointerDown?: (event: PointerEvent<HTMLButtonElement>) => void,
  onPointerUp?: (event: PointerEvent<HTMLButtonElement>) => void,
) {
  const gesture = useRef<'idle' | 'down' | 'pressed' | 'disabled'>('idle');
  // When the press read on release is echoed by a click, that click comes at once. A
  // press that disables the control gets no click at all, and iOS can drop it, so an
  // old press must not swallow the next real click, such as a key or an app shortcut.
  const pressedAt = useRef(0);
  const downAt = useRef({ x: 0, y: 0 });
  useEffect(() => {
    // The action can enable the control again before the click of the same press arrives.
    if (isDisabled) gesture.current = gesture.current === 'pressed' ? 'disabled' : 'idle';
  }, [isDisabled]);
  const isOver = ({ currentTarget, clientX, clientY, pointerType }: PointerEvent<HTMLButtonElement>) => {
    if (pointerType === 'touch' && Math.hypot(clientX - downAt.current.x, clientY - downAt.current.y) <= TAP_ROLL_PX) return true;
    const box = currentTarget.getBoundingClientRect();
    if (clientX >= box.left && clientX <= box.right && clientY >= box.top && clientY <= box.bottom) return true;
    // A touch target can reach outside the box (a pseudo-element): ask what is under the finger.
    return currentTarget.contains(currentTarget.ownerDocument.elementFromPoint?.(clientX, clientY) ?? null);
  };
  return {
    onPointerDown: (event: PointerEvent<HTMLButtonElement>) => {
      onPointerDown?.(event);
      gesture.current = 'down';
      downAt.current = { x: event.clientX, y: event.clientY };
    },
    onPointerUp: (event: PointerEvent<HTMLButtonElement>) => {
      onPointerUp?.(event);
      // A release that did not start here is no press at all: `click` only
      // fires when one element saw both halves of the gesture.
      if (gesture.current !== 'down') return;
      // Anything refused here falls back to the click, if one comes.
      gesture.current = 'idle';
      if (isDisabled || event.button !== 0 || event.defaultPrevented) return;
      // A touch is captured by whatever was pressed, so the coordinates are the
      // only thing that says the finger left the control before it lifted.
      if (!isOver(event)) return;
      gesture.current = 'pressed';
      pressedAt.current = event.timeStamp;
      if (onPress && event.pointerType === 'touch') guardTouchClick(event);
      onPress?.(event);
    },
    onClick: (event: MouseEvent<HTMLButtonElement>) => {
      const isPressed = gesture.current === 'pressed' || (gesture.current === 'disabled' && event.detail > 0);
      const isEcho = isPressed && event.timeStamp - pressedAt.current < TAP_ECHO_MS;
      gesture.current = 'idle';
      if (isEcho) return;
      onPress?.(event);
    },
  };
}

/**
 * iOS selects the text NEAR a long press, so a finger that drifts off a held
 * control paints the page blue. `select-none` on the control does not stop
 * this; only a page that selects nothing does. A touch press makes the page
 * unselectable, and the lift gives it back a moment later, because WebKit can
 * still start a selection just after the finger lifts.
 */
const PRESS_SELECTION_RELEASE_MS = 300;

let pressSelectionRelease: ReturnType<typeof setTimeout> | undefined;

export function holdPageSelection(event: PointerEvent<HTMLElement>) {
  if (event.pointerType === 'mouse') return;
  const root = document.documentElement;
  clearTimeout(pressSelectionRelease);
  root.setAttribute('data-press-hold', '');
  const release = () => {
    window.removeEventListener('pointerup', release, true);
    window.removeEventListener('pointercancel', release, true);
    clearTimeout(pressSelectionRelease);
    pressSelectionRelease = setTimeout(() => root.removeAttribute('data-press-hold'), PRESS_SELECTION_RELEASE_MS);
  };
  window.addEventListener('pointerup', release, true);
  window.addEventListener('pointercancel', release, true);
}
