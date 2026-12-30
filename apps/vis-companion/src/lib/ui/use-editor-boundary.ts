import { useCallback, useLayoutEffect, useRef, type FocusEvent, type KeyboardEvent } from 'react';

type EditorBoundary = {
  onLeave: () => void;
  onCancel: () => void;
  onFieldLeave?: () => void;
  enabled?: boolean;
};

function inEditor(root: HTMLElement, target: EventTarget | null) {
  if (!(target instanceof Node)) return false;
  if (root.contains(target)) return true;
  // Pickers and setting hints render outside the form in a portal.
  return target instanceof Element && !!target.closest('[role="listbox"],[role="menu"],[role="note"]');
}

/** Leave the whole editor once, even when a click blurs a field and removes the form. */
export function useEditorBoundary({ onLeave, onCancel, onFieldLeave, enabled = true }: EditorBoundary) {
  const root = useRef<HTMLElement | null>(null);
  const pending = useRef(false);
  const insidePress = useRef(false);
  const leave = useRef(onLeave);
  useLayoutEffect(() => { leave.current = onLeave; });
  const ref = useCallback((element: HTMLElement | null) => { root.current = element; }, []);
  const commit = useCallback(() => {
    if (!pending.current) return;
    pending.current = false;
    leave.current();
  }, []);

  useLayoutEffect(() => {
    pending.current = enabled;
    if (!enabled) return;
    const press = (event: PointerEvent) => {
      const element = root.current;
      if (!element || event.button > 0) return;
      if (!inEditor(element, event.target)) {
        commit();
        return;
      }
      insidePress.current = true;
      queueMicrotask(() => { insidePress.current = false; });
    };
    window.addEventListener('popstate', commit);
    document.addEventListener('pointerdown', press, true);
    return () => {
      window.removeEventListener('popstate', commit);
      document.removeEventListener('pointerdown', press, true);
    };
  }, [enabled, commit]);

  // Only navigation removes the editor. Reverting a draft merely disables it.
  useLayoutEffect(() => () => {
    if (root.current) commit();
  }, [commit]);

  const arm = () => { pending.current = enabled; };
  return {
    ref,
    onFocus: arm,
    onChangeCapture: arm,
    onBlur(event: FocusEvent<HTMLElement>) {
      if (!enabled) return;
      if (inEditor(event.currentTarget, event.relatedTarget)) {
        if (event.target.matches('input,textarea')) onFieldLeave?.();
        return;
      }
      if (!event.relatedTarget && insidePress.current) return;
      commit();
    },
    onKeyDown(event: KeyboardEvent<HTMLElement>) {
      if (enabled && onFieldLeave && event.key === 'Tab' && !event.defaultPrevented && !event.nativeEvent.isComposing) {
        const inputs = [...event.currentTarget.querySelectorAll<HTMLElement>('input:enabled:not([type=hidden]),textarea:enabled')];
        const at = inputs.indexOf(event.target as HTMLElement);
        const next = inputs[at + (event.shiftKey ? -1 : 1)];
        if (at >= 0 && next) {
          event.preventDefault();
          next.focus();
          return;
        }
      }
      if (!enabled || event.key !== 'Escape' || event.nativeEvent.isComposing || event.defaultPrevented) return;
      event.preventDefault();
      event.stopPropagation();
      pending.current = false;
      onCancel();
    },
  };
}
