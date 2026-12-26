import { useLayoutEffect, type KeyboardEvent, type RefObject } from 'react';
import { hasHardwarePointer } from '../../lib/pointer';
import { isKeyboardInputElement } from '../../lib/viewport';

/** Shared keyboard boundary for framed dialogs and compact editors. */
export function useDialogFocus(
  frame: RefObject<HTMLElement | null>,
  onClose: (() => void) | undefined,
  onKeyDown?: (event: KeyboardEvent<HTMLElement>) => void,
  manageFocus = true,
) {
  useLayoutEffect(() => {
    if (!manageFocus) return;
    const node = frame.current;
    if (!node) return;
    const opener = node.ownerDocument.activeElement;
    if (!node.contains(opener)) node.focus({ preventScroll: true });
    return () => {
      // On a phone, focus in a field asks for the keyboard. Closing a menu must not do that.
      if (isKeyboardInputElement(opener) && !hasHardwarePointer()) return;
      if (opener instanceof HTMLElement && opener.isConnected && !node.contains(opener)) {
        opener.focus({ preventScroll: true });
      }
    };
  }, [frame, manageFocus]);

  return (event: KeyboardEvent<HTMLElement>) => {
    if (event.defaultPrevented || event.nativeEvent.isComposing) return;
    const dialog = event.currentTarget;
    if (!dialog.contains(event.target as Node)) return;
    onKeyDown?.(event);
    if (event.defaultPrevented) return;
    if (event.key === 'Escape' && onClose) {
      event.preventDefault();
      event.stopPropagation();
      onClose();
    } else if (event.key === 'Tab') {
      const tabs = [...dialog.querySelectorAll<HTMLElement>(
        'button, input, select, textarea, a[href], [tabindex], [contenteditable="true"]',
      )].filter((node) => node.tabIndex >= 0 && !node.matches(':disabled') && node.getClientRects().length !== 0);
      const index = tabs.indexOf(event.target as HTMLElement);
      if (!tabs.length || index === -1 || (event.shiftKey ? index === 0 : index === tabs.length - 1)) {
        event.preventDefault();
        (event.shiftKey ? tabs.at(-1) : tabs[0])?.focus();
      }
    }
  };
}
