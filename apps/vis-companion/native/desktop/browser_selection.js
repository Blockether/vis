// Native and proxied pages use the same local picker. No comment text crosses this boundary.
// Labels and paths follow `src/lib/visualization-selection.ts`, without text that a user typed.
(function installVisPicker({ pins = [], theme = {}, review = false } = {}, emit) {
  window.__visCancelPick?.();
  const FIELD = 'input,textarea,select,[contenteditable]:not([contenteditable="false"])';
  const EVENTS = ['touchstart', 'pointerdown', 'pointermove', 'pointerup', 'pointercancel', 'mousedown', 'mouseup',
    'click', 'dblclick', 'auxclick', 'contextmenu', 'keydown', 'scroll'];
  let start; // Where the held primary button went down.
  let press; // Where a released press without a drag went down. Its click follows.
  let timer;
  let stopped = false;

  const styles = ['width', 'height', 'paddingTop', 'paddingRight', 'paddingBottom', 'paddingLeft',
    'borderRadius', 'borderWidth', 'borderColor', 'color', 'backgroundColor', 'fontSize', 'fontWeight'];
  const { accent = 'Highlight', surface = 'Canvas', ink = 'CanvasText', font = 'monospace' } = theme;
  const overlay = document.createElement('vis-pick');
  overlay.setAttribute('aria-hidden', 'true');
  overlay.setAttribute('popover', 'manual');
  overlay.style.cssText = 'all:initial;display:block;position:fixed;inset:0;width:100vw;height:100vh;'
    + 'z-index:2147483647;cursor:crosshair;touch-action:none;overflow:hidden';
  if (review) overlay.style.pointerEvents = 'none';
  function layer(name, css) {
    const node = document.createElement('vis-pick-' + name);
    node.style.cssText = 'all:initial;position:fixed;box-sizing:border-box;pointer-events:none;' + css;
    node.style.fontFamily = font;
    node.style.backgroundColor = surface;
    node.style.color = ink;
    node.style.borderColor = accent;
    overlay.append(node);
    return node;
  }
  const mark = layer('mark', 'display:none;border:2px solid');
  mark.style.backgroundColor = `color-mix(in srgb,${accent} 12%,transparent)`;
  const label = layer('label', 'display:none;max-width:calc(100vw - 8px);padding:3px 6px;font-size:12px;line-height:18px;'
    + 'white-space:nowrap;overflow:hidden;text-overflow:ellipsis;border:1px solid');
  function paint(box, caption) {
    mark.style.display = box ? 'block' : 'none';
    label.style.display = caption ? 'block' : 'none';
    if (!box) return;
    for (const side of ['left', 'top', 'width', 'height']) mark.style[side] = box[side] + 'px';
    if (!caption) return;
    label.textContent = caption;
    const below = box.top + box.height + 4;
    label.style.left = Math.max(4, Math.min(box.left, innerWidth - label.offsetWidth - 4)) + 'px';
    label.style.top = Math.max(4, below + label.offsetHeight <= innerHeight - 4
      ? below : box.top - label.offsetHeight - 4) + 'px';
  }
  // Restrict previews to literal appearance values. Never set URLs or arbitrary page CSS.
  function valid(key, value) {
    if (typeof value !== 'string' || value.length > 128) return false;
    if (key === 'fontWeight') return /^\d{1,4}$/.test(value) && +value > 0 && +value <= 1000;
    if (/color$/i.test(key)) return /^(?:#[a-f\d]{3,8}|rgba?\([\d.,% /]+\)|transparent)$/i.test(value);
    return /^(?:0|(?:\d{1,5}|\d{0,5}\.\d+)px)$/.test(value);
  }
  const restore = [];
  function preview(node, changes) {
    if (!node.hasAttribute('style')) restore.push(() => {
      if (!node.style.length) node.removeAttribute('style');
    });
    for (const key of styles) {
      const value = changes?.[key];
      if (!valid(key, value)) continue;
      const prop = key.replace(/[A-Z]/g, c => '-' + c.toLowerCase());
      const saved = node.style.getPropertyValue(prop);
      const priority = node.style.getPropertyPriority(prop);
      node.style.setProperty(prop, value, 'important');
      const applied = node.style.getPropertyValue(prop);
      restore.push(() => {
        if (node.style.getPropertyValue(prop) === applied) node.style.setProperty(prop, saved, priority);
      });
    }
  }
  function lookup(path) {
    if (path.startsWith('viewport(')) return null;
    try { return document.querySelector(path); } catch { return null; }
  }
  const markers = pins.map(pin => {
    const el = layer('pin', 'display:grid;place-items:center;min-width:20px;height:20px;padding:0 3px;'
      + 'border:2px solid;font-size:12px;font-weight:700;line-height:16px;cursor:pointer');
    el.style.pointerEvents = review ? 'none' : 'auto';
    el.textContent = String(pin.index);
    const node = lookup(pin.path);
    if (node?.style && pin.changes) preview(node, pin.changes);
    return { el, node, pin };
  });
  function place() {
    const placed = [];
    for (const marker of markers) {
      const { el, pin } = marker;
      if (!marker.node?.isConnected) marker.node = lookup(pin.path);
      const box = marker.node?.getBoundingClientRect() ?? pin.rect;
      const visible = box && box.x < innerWidth && box.y < innerHeight && box.x + box.width >= 0 && box.y + box.height >= 0;
      el.style.display = visible ? 'grid' : 'none';
      if (review && marker === markers.at(-1)) paint(visible && { left: box.x, top: box.y, width: box.width, height: box.height });
      if (!visible) continue;
      let left = Math.max(0, Math.min(innerWidth - 24, box.x + box.width - 10));
      const top = Math.max(0, Math.min(innerHeight - 20, box.y - 10));
      while (left >= 22 && placed.some(p => Math.abs(p.left - left) < 22 && Math.abs(p.top - top) < 22)) left -= 22;
      el.style.left = left + 'px';
      el.style.top = top + 'px';
      placed.push({ left, top });
    }
  }
  const resize = markers.length && typeof ResizeObserver !== 'undefined' ? new ResizeObserver(place) : null;
  if (resize) {
    resize.observe(document.documentElement);
    for (const { node } of markers) if (node) resize.observe(node);
  }
  function stop() {
    if (stopped) return;
    stopped = true;
    clearTimeout(timer);
    resize?.disconnect();
    for (const type of events) window.removeEventListener(type, handle, true);
    for (const reset of restore.reverse()) reset();
    overlay.remove();
    if (window.__visCancelPick === stop) delete window.__visCancelPick;
  }
  function send(data) {
    stop();
    if (emit) return emit(data);
    if (data.kind === 'cancel') {
      window.location.href = 'vis-pick://cancel/';
      return;
    }
    const query = new URLSearchParams({label: data.label, path: data.path, rect: JSON.stringify(data.rect)});
    if (data.styles) query.set('styles', JSON.stringify(data.styles));
    if (data.pin) query.set('pin', String(data.pin));
    window.location.href = 'vis-pick://selection/?' + query;
  }
  function select(node, box, pin) {
    const [label, path] = node ? describe(node) : [`Area ${box.width} × ${box.height}`,
      `viewport(x=${box.left}, y=${box.top}, width=${box.width}, height=${box.height}) of ${innerWidth} × ${innerHeight}`];
    const rect = { x: Math.round(box.left), y: Math.round(box.top), width: Math.round(box.width), height: Math.round(box.height) };
    const data = { kind: 'selection', label: label.slice(0, 80), path: path.slice(-320), rect };
    if (node) {
      const computed = getComputedStyle(node);
      data.styles = Object.fromEntries(styles.map(key => [key, (computed[key] || '').slice(0, 128)]));
    }
    if (pin) data.pin = pin.index;
    send(data);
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

  function confirm() {
    const marker = press.marker;
    const node = marker ? marker.node : target(press);
    press = null;
    const rect = marker?.pin.rect;
    if (node) select(node, node.getBoundingClientRect(), marker?.pin);
    else if (rect) select(null, { ...rect, left: rect.x, top: rect.y }, marker.pin);
  }

  function handle(event) {
    const {type} = event;
    if (type === 'scroll' || type === 'resize') {
      if (!start && !review) paint();
      place();
      return;
    }
    if (type === 'keydown' && event.key !== 'Escape') return;
    event.preventDefault();
    event.stopImmediatePropagation();
    const at = {x: event.clientX, y: event.clientY};
    if (type === 'keydown') {
      send({ kind: 'cancel' });
    } else if (type === 'pointerdown' && event.button === 0) {
      start = { ...at, marker: markers.find(({el}) => el === event.target) };
      press = null;
      // Keep the drag when the pointer leaves the page.
      overlay.setPointerCapture?.(event.pointerId);
    } else if (type === 'pointermove') {
      const box = start && area(start, at);
      const marker = start?.marker ?? markers.find(({el}) => el === event.target);
      const node = marker?.node ?? target(start || at);
      if (box) paint(box, `${box.width} × ${box.height}`);
      else if (node) {
        const [name] = describe(node);
        paint(node.getBoundingClientRect(), `<${node.localName}>` + (name === node.localName ? '' : ' ' + name.slice(0, 80)));
      } else paint();
    } else if (type === 'pointercancel') {
      start = null;
      paint();
    } else if (type === 'pointerup' && event.button === 0 && start) {
      const box = area(start, at);
      if (box) {
        // Wait for the click that can follow a drag, so that it does not reach the page.
        const node = target(start);
        const bounds = node?.getBoundingClientRect();
        const inside = bounds && node === target(at) && box.left >= bounds.left && box.top >= bounds.top &&
          box.left + box.width <= bounds.right && box.top + box.height <= bounds.bottom;
        timer = setTimeout(() => inside ? select(node, bounds) : select(null, box));
      } else {
        press = start;
        // Mobile WebKit suppresses the click after a captured touch.
        if (event.pointerType === 'touch') confirm();
      }
      start = null;
    } else if (type === 'click' && press) {
      confirm();
    }
  }

  const events = review ? ['scroll', 'resize'] : [...EVENTS, 'resize'];
  // Stop the synthesized tap before releasing the overlay over a real page control.
  for (const type of events) window.addEventListener(type, handle, type === 'touchstart'
    ? { capture: true, passive: false } : true);
  window.__visCancelPick = stop;
  document.documentElement.append(overlay);
  // The top layer also covers an open dialog of the page.
  overlay.showPopover?.();
  place();
  return stop;
})
