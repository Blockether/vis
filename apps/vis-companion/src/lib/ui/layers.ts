/** Native dialog panels and popovers with dialog semantics. */
export const DIALOG_SELECTOR = 'dialog[open], [role="dialog"]';

/**
 * Mount full-screen layers inside the app shell. On iOS and mobile web the
 * keyboard pins the shell to the visible area. A layer fixed to the body
 * would still extend under the keyboard and could hide the focused field.
 * Use the body when the shell is not yet available.
 */
export function overlayLayer(): {
  host: HTMLElement;
  position: 'absolute' | 'fixed';
} {
  const host = document.querySelector<HTMLElement>('[data-viewport-shell]') ?? document.body;
  return { host, position: host === document.body ? 'fixed' : 'absolute' };
}

/**
 * Mount a session layer inside the session pane so the list and header stay usable.
 * The pane is inside the shell, so the layer follows the keyboard with the shell.
 * Use the app layer when there is no session on screen.
 */
export function sessionLayer(): {
  host: HTMLElement;
  position: 'absolute' | 'fixed';
} {
  const host = document.querySelector<HTMLElement>('[data-session-surface]');
  return host ? { host, position: 'absolute' } : overlayLayer();
}

/** Keep the close handler and its accessible name together. */
export function closeWith(
  onClose: (() => void) | undefined,
  label: string,
): { onClose: () => void; closeLabel: string } | { onClose?: undefined; closeLabel?: undefined } {
  return onClose ? { onClose, closeLabel: label } : {};
}
