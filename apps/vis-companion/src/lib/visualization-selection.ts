export type VisualPick = {label: string; path: string};

export function isVisualSelection(value: unknown): value is VisualPick[] {
  return Array.isArray(value) && value.length <= 12 && value.every(item =>
    typeof item?.label === 'string' && item.label.length > 0 && item.label.length <= 80
    && typeof item.path === 'string' && item.path.length > 0 && item.path.length <= 320);
}

// Capture input before the fragment installs handlers. Keep nodes inside the sandbox.
export const VISUALIZATION_SELECTION = `
(() => {
  const picked = new Set();
  let active = false;
  let hover;
  function highlight(node) {
    hover?.removeAttribute('data-vis-hover');
    hover = node;
    hover?.setAttribute('data-vis-hover', '');
  }
  function describe(node) {
    const parts = [];
    for (let el = node; el && el !== document.body && parts.length < 8; el = el.parentElement) {
      if (el.id) {
        parts.unshift(el.localName + '#' + CSS.escape(el.id));
        break;
      }
      const index = Array.prototype.indexOf.call(el.parentElement.children, el) + 1;
      parts.unshift(el.localName + ':nth-child(' + index + ')');
    }
    const label = node.getAttribute('aria-label') || node.getAttribute('alt') || node.title
      || node.innerText || node.textContent;
    return {label: (String(label || '').trim().replace(/\\s+/g, ' ') || node.localName).slice(0, 80),
      path: parts.join(' > ').slice(-320)};
  }
  function target(event) {
    const node = event.target;
    if (!(node instanceof Element) || node === document.body || !document.body.contains(node)) return;
    return node.closest('button,a,input,select,textarea,[role="button"],svg') || node;
  }
  window.addEventListener('message', event => {
    if (event.source !== parent || typeof event.data?.visualPicking !== 'boolean') return;
    active = event.data.visualPicking;
    document.body.style.setProperty('--vis-pick-color', event.data.accent || 'Highlight');
    document.body.toggleAttribute('data-vis-picking', active);
    highlight();
    picked.forEach(node => node.removeAttribute('data-vis-picked'));
    picked.clear();
  });
  window.addEventListener('pointerover', event => {
    if (active) highlight(target(event));
  }, true);
  window.addEventListener('pointerout', () => highlight(), true);
  window.addEventListener('keydown', event => {
    if (active && event.key === 'Escape') {
      event.stopImmediatePropagation();
      parent.postMessage({visualSelection: [], exitPicking: true}, '*');
    }
  }, true);
  function intercept(event) {
    if (!active) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    if (event.type !== 'click') return;
    const node = target(event);
    if (!node) return;
    highlight();
    for (const previous of picked) if (!previous.isConnected) picked.delete(previous);
    if (picked.has(node)) picked.delete(node);
    else if (picked.size < 12) picked.add(node);
    node.toggleAttribute('data-vis-picked', picked.has(node));
    parent.postMessage({visualSelection: Array.from(picked, describe)}, '*');
  }
  for (const type of ['pointerdown','pointerup','mousedown','mouseup','click','dblclick','auxclick']) {
    window.addEventListener(type, intercept, true);
  }
})();
`;
