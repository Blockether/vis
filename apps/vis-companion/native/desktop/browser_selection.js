// The host evaluates this file in the open page to pick one element or one area.
// Labels and paths follow `src/lib/visualization-selection.ts`, without text that a user typed.
(() => {
  window.__visCancelPick?.();
  const FIELD = 'input,textarea,select,[contenteditable]:not([contenteditable="false"])';
  const EVENTS = ['pointerdown', 'pointermove', 'pointerup', 'pointercancel', 'mousedown', 'mouseup',
    'click', 'dblclick', 'auxclick', 'contextmenu', 'keydown', 'scroll'];
  let start; // Where the held primary button went down.
  let press; // Where a released press without a drag went down. Its click follows.
  let timer;

  // The overlay takes the input, so frames and disabled controls below it get none.
  const overlay = document.createElement('vis-pick');
  overlay.setAttribute('aria-hidden', 'true');
  overlay.setAttribute('popover', 'manual');
  overlay.style.cssText = 'all:initial;display:block;position:fixed;inset:0;width:100vw;height:100vh;'
    + 'z-index:2147483647;cursor:crosshair;touch-action:none;overflow:hidden';
  const mark = document.createElement('vis-pick-mark');
  mark.style.cssText = 'all:initial;display:none;position:fixed;box-sizing:border-box;pointer-events:none;'
    + 'border:2px solid Highlight;background:color-mix(in srgb,Highlight 20%,transparent)';
  overlay.append(mark);

  function stop() {
    clearTimeout(timer);
    for (const type of EVENTS) window.removeEventListener(type, handle, true);
    overlay.remove();
    delete window.__visCancelPick;
  }
  function send(url) {
    stop();
    window.location.href = url;
  }
  function select(label, path) {
    send('vis-pick://selection/?' + new URLSearchParams({label: label.slice(0, 80), path: path.slice(-320)}));
  }
  function paint(box) {
    mark.style.display = box ? 'block' : 'none';
    if (box) for (const side of ['left', 'top', 'width', 'height']) mark.style[side] = box[side] + 'px';
  }
  function target({x, y}) {
    const node = document.elementsFromPoint(x, y).find(el => !overlay.contains(el));
    if (!node || node === document.body || !document.body.contains(node)) return null;
    return node.closest('button,a,input,select,textarea,[role="button"],svg') || node;
  }
  function area(from, to) {
    const clamp = (value, max) => Math.round(Math.min(Math.max(value, 0), max));
    const [x1, x2] = [clamp(from.x, innerWidth), clamp(to.x, innerWidth)];
    const [y1, y2] = [clamp(from.y, innerHeight), clamp(to.y, innerHeight)];
    const box = {left: Math.min(x1, x2), top: Math.min(y1, y2), width: Math.abs(x1 - x2), height: Math.abs(y1 - y2)};
    return Math.max(box.width, box.height) > 4 ? box : null;
  }
  const squash = text => text.replace(/\s+/g, ' ');
  // Visible text only. Stops early, because the label is short and the page can be large.
  function read(node) {
    const {display, visibility} = getComputedStyle(node);
    if (display === 'none' || node.matches(FIELD)) return '';
    let text = '';
    for (const child of node.childNodes) {
      if (child.nodeType === 1) text = squash(text + read(child));
      else if (child.nodeType === 3 && visibility === 'visible') text = squash(text + child.data);
      if (text.length > 81) break;
    }
    return display.startsWith('inline') ? text : ` ${text} `;
  }
  // Use attributes and siblings: a form field named `id` or `children` hides that property of its form.
  function describe(node) {
    const parts = [];
    for (let el = node; el && el !== document.body && parts.length < 8; el = el.parentElement) {
      const id = el.getAttribute('id');
      if (id) {
        parts.unshift(el.localName + '#' + CSS.escape(id));
        break;
      }
      let index = 1;
      for (let prev = el.previousElementSibling; prev; prev = prev.previousElementSibling) index++;
      parts.unshift(`${el.localName}:nth-child(${index})`);
    }
    const name = ['aria-label', 'alt', 'title', 'placeholder'].map(key => node.getAttribute(key)).find(Boolean);
    const label = name || (node.closest(FIELD) ? '' : read(node));
    return [squash(label).trim() || node.localName, parts.join(' > ')];
  }

  function handle(event) {
    const {type} = event;
    if (type === 'scroll') {
      if (!start) paint();
      return;
    }
    if (type === 'keydown' && event.key !== 'Escape') return;
    event.preventDefault();
    event.stopImmediatePropagation();
    const at = {x: event.clientX, y: event.clientY};
    if (type === 'keydown') {
      send('vis-pick://cancel/');
    } else if (type === 'pointerdown' && event.button === 0) {
      start = at;
      press = null;
      // Keep the drag when the pointer leaves the page.
      overlay.setPointerCapture?.(event.pointerId);
    } else if (type === 'pointermove') {
      paint((start && area(start, at)) || target(start || at)?.getBoundingClientRect());
    } else if (type === 'pointercancel') {
      start = null;
      paint();
    } else if (type === 'pointerup' && event.button === 0 && start) {
      const box = area(start, at);
      if (box) {
        // Wait for the click that can follow a drag, so that it does not reach the page.
        timer = setTimeout(() => select(`Area ${box.width} × ${box.height}`,
          `viewport(x=${box.left}, y=${box.top}, width=${box.width}, height=${box.height}) of ${innerWidth} × ${innerHeight}`));
      } else {
        press = start;
      }
      start = null;
    } else if (type === 'click' && press) {
      const node = target(press);
      press = null;
      if (node) select(...describe(node));
    }
  }

  for (const type of EVENTS) window.addEventListener(type, handle, true);
  window.__visCancelPick = stop;
  document.documentElement.append(overlay);
  // The top layer also covers an open dialog of the page.
  overlay.showPopover?.();
})();
