/** A new font can already be loaded and leave the box width unchanged.
 * Share one observer across all measured text. Ignore body and title updates. */
const listeners = new Set<() => void>();
let observer: MutationObserver | undefined;

export function watchTypography(listener: () => void) {
  listeners.add(listener);
  if (!observer) {
    observer = new MutationObserver((changes) => {
      const changed = changes.some((change) =>
        change.type === 'attributes' || change.target instanceof HTMLStyleElement ||
        [...change.addedNodes, ...change.removedNodes].some((node) => node instanceof HTMLStyleElement),
      );
      if (changed) for (const notify of listeners) notify();
    });
    observer.observe(document.documentElement, { attributeFilter: ['data-style', 'style'] });
    observer.observe(document.head, { childList: true, subtree: true });
  }
  return () => {
    listeners.delete(listener);
    if (!listeners.size) {
      observer?.disconnect();
      observer = undefined;
    }
  };
}
