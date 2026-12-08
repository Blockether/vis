/**
 * WHERE A LAYER THAT COVERS THE APP IS MOUNTED, AND HOW IT IS POSITIONED.
 *
 * The native iOS keyboard pins the app SHELL — not the layout viewport — to the
 * visible glass (`useVisualViewportShell`), and the same is true of a mobile web
 * browser, whose `dvh` never subtracts a keyboard. A layer portalled to
 * `document.body` therefore keeps the full glass height and leaves everything at
 * its bottom edge, focused fields included, underneath the keyboard.
 *
 * So every full-screen layer mounts INSIDE the shell and is `absolute` in it;
 * `fixed` on the body is only the fallback for a mount taken before the shell
 * exists. `Modal` and the opened document (`DocArtifact`) are both that layer,
 * which is why the rule is one function rather than two copies of a selector.
 */
export function overlayLayer(): {
  host: HTMLElement;
  position: 'absolute' | 'fixed';
} {
  const host = document.querySelector<HTMLElement>('[data-viewport-shell]') ?? document.body;
  return { host, position: host === document.body ? 'fixed' : 'absolute' };
}

/**
 * WHERE A LAYER THAT COVERS ONLY THE OPEN SESSION MOUNTS.
 *
 * A run is the session's own work, and the desk beside it is not part of the
 * question: on a wide window the app layer dimmed the session list and the
 * header along with the transcript, so one opened run took the whole screen.
 * The session screen marks its own positioned root (`data-session-surface`),
 * and a layer that belongs to that session stands `absolute` INSIDE it — scrim,
 * box and all — leaving everything outside the pane legible and clickable.
 *
 * That root is itself inside the shell, so such a layer keeps the keyboard
 * behaviour `overlayLayer` exists for. With no session on screen there is
 * nothing to stand in, and the app shell is the fallback.
 */
export function sessionLayer(): {
  host: HTMLElement;
  position: 'absolute' | 'fixed';
} {
  const host = document.querySelector<HTMLElement>('[data-session-surface]');
  return host ? { host, position: 'absolute' } : overlayLayer();
}

/**
 * The way out as ONE value: the handler and the name that goes with it, or nothing
 * at all. A surface whose own `onClose` is optional spreads this, so the pair can
 * never come apart on the way down — an unnamed X is a screen reader saying
 * "button" and nothing else.
 */
export function closeWith(
  onClose: (() => void) | undefined,
  label: string,
): { onClose: () => void; closeLabel: string } | { onClose?: undefined; closeLabel?: undefined } {
  return onClose ? { onClose, closeLabel: label } : {};
}
