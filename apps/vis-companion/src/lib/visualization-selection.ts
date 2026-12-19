export type VisualPick = {id: number; label: string; path: string; comment: string};
type PickMessage = Omit<VisualPick, 'comment'> & {box: {left: number; top: number; bottom: number}};

export function isVisualPick(value: unknown): value is PickMessage {
  const item = value as PickMessage;
  return Number.isSafeInteger(item?.id) && typeof item.label === 'string' && item.label.length > 0
    && item.label.length <= 80 && typeof item.path === 'string' && item.path.length > 0 && item.path.length <= 320
    && [item.box?.left, item.box?.top, item.box?.bottom].every(Number.isFinite);
}

// Capture input before the fragment installs handlers. Keep nodes inside the sandbox.
export const VISUALIZATION_SELECTION = `
(() => {
  const picked = new Map();
  let active = false;
  let nextId = 0;
  let hover;
  function bounds(node) {
    if (node.childElementCount === 0 && node.textContent.trim() &&
        !node.matches('button,a,select,textarea,[role="button"],svg,svg *')) {
      const range = document.createRange();
      range.selectNodeContents(node);
      const text = range.getBoundingClientRect?.();
      if (text?.width && text.height) return text;
    }
    return node.getBoundingClientRect();
  }
  function paint(node, mark) {
    const box = bounds(node);
    Object.assign(mark.style, {left: box.left + 'px', top: box.top + 'px',
      width: box.width + 'px', height: box.height + 'px'});
    return box;
  }
  function outline(node, kind) {
    const mark = document.createElement('div');
    mark.setAttribute('data-vis-' + kind, '');
    mark.setAttribute('aria-hidden', 'true');
    document.documentElement.append(mark);
    return mark;
  }
  function highlight(node) {
    hover?.remove();
    hover = node && !picked.has(node) ? outline(node, 'hover') : null;
    if (hover) paint(node, hover);
  }
  function redraw(event) {
    if (!active) return;
    highlight();
    picked.forEach(({mark}, node) => paint(node, mark));
    if (event.type === 'scroll') parent.postMessage({closeVisualComment: true}, '*');
  }
  window.addEventListener('scroll', redraw, true);
  window.addEventListener('resize', redraw);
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
    if (event.source !== parent) return;
    if (Number.isSafeInteger(event.data?.removeVisualPick)) {
      for (const [node, {id, mark}] of picked) {
        if (id !== event.data.removeVisualPick) continue;
        mark.remove();
        picked.delete(node);
      }
    }
    if (typeof event.data?.visualPicking !== 'boolean') return;
    active = event.data.visualPicking;
    document.documentElement.style.setProperty('--vis-pick-color', event.data.accent || 'Highlight');
    document.body.toggleAttribute('data-vis-picking', active);
    highlight();
    picked.forEach(({mark}) => mark.remove());
    picked.clear();
  });
  window.addEventListener('pointerover', event => {
    if (active) highlight(target(event));
  }, true);
  window.addEventListener('pointerout', () => highlight(), true);
  window.addEventListener('keydown', event => {
    if (active && event.key === 'Escape') {
      event.stopImmediatePropagation();
      parent.postMessage({exitPicking: true}, '*');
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
    if (!picked.has(node)) {
      if (picked.size >= 12) return;
      picked.set(node, {id: ++nextId, mark: outline(node, 'picked')});
    }
    const {id, mark} = picked.get(node);
    const {left, top, bottom} = paint(node, mark);
    parent.postMessage({visualPick: {id, ...describe(node), box: {left, top, bottom}}}, '*');
  }
  for (const type of ['pointerdown','pointerup','mousedown','mouseup','click','dblclick','auxclick']) {
    window.addEventListener(type, intercept, true);
  }
})();
`;
