import type { Picker, PickerPosition, Selection } from '../lib/browser-annotations';
import type { BrowserCommand, BrowserUiCommand } from '../lib/browser-command';

type PageKey = Extract<BrowserCommand, { kind: 'press' }>['key'];
type Direction = Extract<BrowserCommand, { kind: 'scroll' }>['direction'];
type Done = (ok: boolean, text: string) => void;
type Field = HTMLInputElement | HTMLTextAreaElement;
type Control = HTMLElement & { href?: string; name?: string; type?: string };
interface Reference {
  element: Control;
  label: string;
  href?: string;
  id: string;
  name?: string;
  type?: string;
  context: string | null;
}

interface Trace {
  start: number;
  clicks: number;
  inputs: number;
  events: AbortController;
  observer?: PerformanceObserver;
  observe?: (entries: PerformanceEntry[]) => void;
  longTasks?: number;
  blockingMs?: number;
  longestTaskMs?: number;
  network?: {
    resources: number;
    failedRequests: number;
    unknownStatuses: number;
    transferBytes: number;
    slowestResourceMs: number;
    countsByType: Partial<Record<ResourceType, number>>;
  };
  waiting: Set<{ filter: string; accept: (row: Resource) => void }>;
}

type ResourceType = 'img' | 'script' | 'link' | 'fetch' | 'beacon' | 'xmlhttprequest' | 'css' | 'iframe' | 'audio' | 'video' | 'font' | 'other';

interface Resource {
  id: string;
  type: ResourceType;
  extension?: string;
  origin: 'same' | 'other';
  status: number | null;
  durationMs: number;
  transferBytes: number;
}

interface Observation {
  row: Resource;
  startMs: number;
  decodedBytes: number;
  dnsMs: number | null;
  connectionMs: number | null;
  waitingMs: number | null;
  firstByteMs: number | null;
  downloadMs: number | null;
}

interface Network {
  rows: Map<string, Observation>;
  first: Map<string, Observation>;
  observer?: PerformanceObserver;
  previous?: Map<string, string[]>;
}

interface PageError { kind: string; atMs: number; line?: number; column?: number }
interface State {
  url: string;
  serial: number;
  refs: Map<string, Reference>;
  ids: WeakMap<Control, string>;
  life: AbortController;
  expiry?: number;
  dom?: MutationObserver;
  nodes?: NodeListOf<Control>;
  search?: string[];
  field?: string;
  errors?: { errors: number; unhandledRejections: number; entries: PageError[] };
  trace?: Trace;
  report?: string;
  network?: Network;
}

// A cooperating website loads this script with data-vis-parent set to its exact Vis origin.
// The desktop host invokes the returned function on the same child webview for each operation.
export function createBrowserRunner(keys: readonly PageKey[], installPicker: (
  options: Picker, emit: (event: ({ kind: 'selection' } & Selection) | PickerPosition | { kind: 'cancel' }) => void,
) => () => void) {
  const key = Symbol.for('vis.browser.document');
  const host: Window & { [key]?: State } = window;
  const isField = (element: Element): element is Field => element.matches('input,textarea');
  const native = 'a[href],button,input,textarea,select,summary';
  const roles = ['button', 'link', 'checkbox', 'switch', 'radio', 'tab', 'menuitem', 'option', 'combobox'];
  const controls = native + ',[onclick],' + roles.map(role => '[role="' + role + '" i]').join(',');
  const content = 'h1,h2,h3,h4,h5,h6,p,li,td,th,pre,blockquote,[role="heading"],[role="status"],[role="alert"]';
  const candidates = native + ',[role],[onclick],[tabindex],' + content + ',div,span';
  const editable = ['text', 'search', 'url', 'email', 'tel', 'number', 'textarea'];
  const compact = (value: string) => (value || '').replace(/\s+/g, ' ').trim();
  const text = (node: Element) => (node instanceof HTMLElement ? node.innerText : undefined) ?? node.textContent ?? '';

  // Twelve decimal digits fit four number tokens. Start at a fresh random offset per document.
  function nonce() {
    const [high, low] = crypto.getRandomValues(new Uint32Array(2));
    return (high % 1e6) * 1e6 + low % 1e6;
  }

  function nextId(state: State, kind: 'e' | 'r') {
    state.serial = (state.serial + 1) % 1e12;
    return kind + String(state.serial).padStart(12, '0');
  }

  function detach(state?: State) {
    if (!state) return;
    clearTimeout(state.expiry);
    state.dom?.disconnect();
    state.network?.observer?.disconnect();
    state.trace?.events.abort();
    state.trace?.observer?.disconnect();
    state.life.abort();
    delete host[key];
  }

  function current() {
    if (host[key]?.url !== location.href) detach(host[key]);
    const state: State = host[key] ??= {
      url: location.href, serial: nonce(),
      refs: new Map(), ids: new WeakMap(), life: new AbortController(),
    };
    if (!state.expiry) window.addEventListener('pagehide', () => detach(state), { signal: state.life.signal });
    clearTimeout(state.expiry);
    state.expiry = window.setTimeout(() => detach(state), 300000);
    return state;
  }

  function listen(state: State) {
    if (state.errors) return;
    const entries: PageError[] = [];
    const counters = state.errors = { errors: 0, unhandledRejections: 0, entries };
    const options = { signal: state.life.signal };
    // Report locations and standard exception classes only. Messages, stacks and URLs
    // can contain form data. The local inspector has the full console.
    function record(kind: string, line?: number, column?: number) {
      if (entries.length === 24) entries.shift();
      entries.push({ kind, atMs: Math.round(performance.now()), line, column });
    }
    window.addEventListener('error', event => {
      counters.errors++;
      const kind = [TypeError, RangeError, ReferenceError, SyntaxError, URIError]
        .find(type => event.error instanceof type)?.name ?? 'Error';
      record(kind, event.lineno, event.colno);
    }, options);
    window.addEventListener('unhandledrejection', () => {
      counters.unhandledRejections++;
      record('Unhandled rejection');
    }, options);
  }

  // Labels can wrap a select or point to a textarea. Never use a field as label text.
  function labelText(node?: Element | null): string {
    if (!node || node.matches('input,textarea,select,[contenteditable]')) return '';
    if (!node.childElementCount || !node.querySelector('input,textarea,select,[contenteditable]')) return text(node);
    return Array.from(node.childNodes, child => child instanceof Element ? labelText(child) :
      child.nodeType === 3 ? child.textContent : '').join(' ');
  }

  function ariaName(element: Element) {
    const ids = element.getAttribute('aria-labelledby');
    return (ids && ids.trim().split(/\s+/).map(id => labelText(document.getElementById(id))).join(' ').trim()) ||
      element.getAttribute('aria-label');
  }

  const disabled = (element: Element) => element.matches(':disabled') || element.closest('[aria-disabled=true i]');

  function visible(element: Control, rect = element.getBoundingClientRect(), reading = false) {
    if (!element.isConnected || element.ownerDocument !== document || !rect.width || !rect.height ||
      element.closest('[hidden],[inert],[aria-hidden=true i],[contenteditable]') || (!reading && disabled(element))) return false;
    if (element.checkVisibility) {
      if (!element.checkVisibility({ checkOpacity: true, checkVisibilityCSS: true, opacityProperty: true, visibilityProperty: true })) return false;
    } else {
      for (let node: HTMLElement | null = element; node; node = node.parentElement) {
        const style = getComputedStyle(node);
        if (style.visibility !== 'visible' || style.display === 'none' || style.opacity === '0') return false;
      }
    }
    if (isField(element) || element instanceof HTMLSelectElement) {
      if (element.localName !== 'select' && !editable.includes(element.type) && !['checkbox', 'radio', 'button', 'submit'].includes(element.type)) return false;
      const hint = [element.autocomplete, element.name, element.id, ('placeholder' in element ? element.placeholder : ''), element.getAttribute('aria-label'),
        ariaName(element), labelText(element.labels?.[0])].join(' ');
      if (/password|passwd|secret|one.time|\botp\b|\bpin\b|cc-|credit.card|card.number|cvv|cvc|token/i.test(hint)) return false;
    }
    return true;
  }

  function controlRole(element: Control) {
    const explicit = element.getAttribute('role')?.trim().toLowerCase();
    if (explicit && roles.includes(explicit)) return explicit;
    switch (element.localName) {
      case 'a': return element.hasAttribute('href') ? 'link' : '';
      case 'button': case 'summary': return 'button';
      case 'textarea': return 'textbox';
      case 'select': return element instanceof HTMLSelectElement && element.multiple ? 'listbox' : 'combobox';
      case 'input':
        switch (element.type) {
          case 'radio': case 'checkbox': return element.type;
          case 'submit': case 'button': return 'button';
          case 'search': return 'searchbox';
          case 'number': return 'spinbutton';
          default: return 'textbox';
        }
    }
    if (!element.childElementCount && (typeof element.onclick === 'function' || getComputedStyle(element).cursor === 'pointer') &&
      !element.parentElement?.closest(controls)) return 'button';
    return '';
  }

  function describe(element: Control, role: string) {
    const name = ariaName(element);
    if (isField(element) || element instanceof HTMLSelectElement) {
      const button = element.type === 'button' || element.type === 'submit';
      return compact(role + ' ' + (name || labelText(element.labels?.[0]) || ('placeholder' in element ? element.placeholder : '') ||
        element.title || (button && element.getAttribute('value')) || ''));
    }
    const kind = role || (element.matches('h1,h2,h3,h4,h5,h6') ? 'heading' : element.getAttribute('role'));
    return compact((kind ? kind + ' ' : '') + (name || text(element) || element.title || ''));
  }

  function flags(element: Control) {
    let extra = '';
    if (element instanceof HTMLInputElement && (element.type === 'checkbox' || element.type === 'radio')) {
      extra += element.indeterminate ? ' mixed' : element.checked ? ' checked' : ' unchecked';
    } else if (element instanceof HTMLSelectElement) {
      const selected = element.multiple ? element.selectedOptions.length : element.selectedIndex + 1;
      extra += ' selected ' + selected + '/' + element.options.length;
    } else if (isField(element) && editable.includes(element.type)) {
      if (element.value) extra += ' filled';
      if (element.readOnly) extra += ' readonly';
    }
    for (const [attribute, yes, no] of [
      ['aria-checked', 'checked', 'unchecked'], ['aria-selected', 'selected', ''],
      ['aria-pressed', 'pressed', ''], ['aria-expanded', 'expanded', 'collapsed'],
    ]) {
      const value = element.getAttribute(attribute);
      if (value === 'true') extra += ' ' + yes;
      else if (value === 'false' && no) extra += ' ' + no;
      else if (value === 'mixed') extra += ' mixed';
    }
    if ('required' in element && element.required) extra += ' required';
    if (element === document.activeElement) extra += ' focused';
    return extra;
  }

  // A virtual list can reuse the same Delete button for a different record.
  function context(element: Control) {
    const row = element.closest('li,tr,[role=row],[role=listitem]');
    return row && JSON.stringify([row.id, row.getAttribute('data-id'), row.getAttribute('data-key'),
      row.getAttribute('aria-rowindex'), ariaName(row), compact(labelText(row))]);
  }

  function same(held: Reference | undefined, element: Control, label: string) {
    return held && held.label === label && held.href === element.href &&
      held.id === element.id && held.name === element.name && held.type === element.type && held.context === context(element);
  }

  function reference(state: State, element: Control, label: string) {
    const previous = state.ids.get(element);
    if (previous && same(state.refs.get(previous), element, label)) return previous;
    if (previous) state.refs.delete(previous);
    if (state.refs.size >= 512) {
      const oldest = state.refs.keys().next();
      if (!oldest.done) state.refs.delete(oldest.value);
    }
    const ref = nextId(state, 'e');
    state.ids.set(element, ref);
    state.refs.set(ref, { element, label, href: element.href, id: element.id, name: element.name, type: element.type, context: context(element) });
    return ref;
  }

  // Cache candidate nodes, never visibility, geometry, form state or action eligibility.
  // takeRecords also covers a control edited synchronously between two calls.
  function nodes(state: State) {
    const reset = () => { state.nodes = undefined; state.search = undefined; };
    if (!state.dom) {
      state.dom = new MutationObserver(reset);
      state.dom.observe(document, { subtree: true, childList: true, characterData: true, attributes: true });
    } else if (state.dom.takeRecords().length) reset();
    return state.nodes ??= document.querySelectorAll<Control>(candidates);
  }

  function read(state: State, query?: string, hidden?: Set<Control>) {
    const elements = nodes(state);
    const lines = [];
    const seen = new Set();
    const search = query ? (state.search ??= []) : [];
    const width = innerWidth;
    const height = innerHeight;
    let paragraph: Element | undefined;
    let length = 0, prose = 0, truncated = false;
    for (let i = 0; i < elements.length; i++) {
      const element = elements[i];
      let rect;
      if (!query) {
        rect = element.getBoundingClientRect();
        if (rect.top >= height || rect.bottom <= 0 || rect.left >= width || rect.right <= 0 || !rect.width || !rect.height) continue;
      } else if (search[i] !== undefined && !search[i].includes(query)) continue;

      const role = controlRole(element);
      if (!role && paragraph?.contains(element)) continue;
      const nested = element.childElementCount && element.querySelector(native + ',[contenteditable]');
      if (role && nested) continue;
      if (!role && !element.matches(content)) {
        if (element.parentElement?.closest(controls + ',' + content)) continue;
        if (element.childElementCount && !Array.from(element.childNodes).some(child => child.nodeType === 3 && child.textContent?.trim())) continue;
      }
      // Keep direct instructions around inline controls, without duplicating their names.
      const label = nested ? compact(Array.from(element.childNodes, node =>
        node.nodeType === 3 ? node.textContent : '').join(' ')) : describe(element, role);
      const lower = query ? label.toLowerCase() : '';
      if (query && i < 16000 && label.length <= 512 && !element.hasAttribute('aria-labelledby') &&
        !element.matches('input,textarea,select') && !element.childElementCount) search[i] = lower;
      const index = query ? lower.indexOf(query) : 0;
      if (index < 0 || !label) continue;
      if (!visible(element, rect, true)) {
        if (hidden && hidden.size < 24) hidden.add(element);
        continue;
      }
      if (!role && seen.has(label)) continue;
      const start = Math.max(0, index - 60);
      let line = (start ? '…' : '') + label.slice(start, start + 180) + (label.length > start + 180 ? '…' : '');
      if (role) {
        line = disabled(element) ? line + ' disabled' : '[' + reference(state, element, label) + '] ' + line + flags(element);
      } else {
        // Leave space for controls in a long article or table.
        if (seen.size >= 50 || prose + line.length > 3600) { truncated = true; continue; }
        seen.add(label);
        if (!nested && element.childElementCount) paragraph = element;
        prose += line.length + 1;
      }
      if (hidden) return line;
      if (length + line.length > 8000 || lines.length >= 100) {
        truncated = true;
        break;
      }
      lines.push(line);
      length += line.length + 1;
    }
    if (truncated) lines.push('… truncated (' + lines.length + ' shown). Use find for more.');
    return lines.join('\n');
  }

  // An empty snapshot may have raced the first render. Give only that case a short grace period.
  function wait(state: State, query: string | undefined, done: Done) {
    const hidden = query ? new Set<Control>() : undefined;
    if (query) {
      const match = read(state, query, hidden);
      if (match) return done(true, match);
    }
    let pending: number | undefined;
    let probe: number | undefined;
    const cancel = () => finish(false, 'Browser control stopped.');
    const events = new AbortController();
    const observer = new MutationObserver(wake);
    function wake() {
      if (pending === undefined) pending = window.setTimeout(check, 24);
    }
    // CSSOM changes have no mutation event. Probe only known hidden matches, never the whole page.
    function watchHidden() {
      if (!hidden?.size) return;
      probe = window.setTimeout(() => {
        for (const element of hidden) {
          if (visible(element, undefined, true)) return check();
        }
        watchHidden();
      }, 220);
    }
    function finish(ok: boolean, text: string) {
      if (events.signal.aborted) return;
      events.abort();
      observer.disconnect();
      clearTimeout(pending);
      clearTimeout(probe);
      clearTimeout(deadline);
      state.life.signal.removeEventListener('abort', cancel);
      done(ok, text);
    }
    function check(final = false) {
      clearTimeout(pending);
      clearTimeout(probe);
      pending = undefined;
      if (document.hidden || state.url !== location.href || state.life.signal.aborted) return cancel();
      try {
        hidden?.clear();
        const found = read(state, query, hidden);
        if (found) return finish(true, found);
        if (final) return query ? finish(false, 'Text did not appear within 3 seconds.') :
          finish(true, 'No readable elements on the page yet.');
        watchHidden();
      } catch {
        cancel();
      }
    }
    const deadline = window.setTimeout(() => check(true), query ? 3000 : 220);
    watchHidden();
    state.life.signal.addEventListener('abort', cancel, { once: true });
    observer.observe(document, { childList: true, subtree: true, attributes: true, characterData: true });
    // Stylesheets and animations can reveal an element without mutating its DOM.
    for (const event of ['load', 'transitionend', 'animationend', 'toggle', 'input', 'change', 'resize', 'visibilitychange']) {
      window.addEventListener(event, wake, { capture: true, signal: events.signal });
    }
  }

  function target(state: State, ref: string) {
    const held = state.refs.get(ref);
    const element = held?.element;
    const role = element && controlRole(element);
    if (!element || !role || state.url !== location.href || !visible(element) || !same(held, element, describe(element, role)) ||
      (element.childElementCount && element.querySelector(native + ',[contenteditable]'))) throw new Error('Page changed.');
    return element;
  }

  function interact(state: State, command: Extract<BrowserCommand, { kind: 'click' | 'fill' }>, done: Done) {
    const element = target(state, command.ref);
    if (command.kind === 'click') {
      state.field = undefined;
      element.scrollIntoView({ block: 'nearest' });
      if (window === window.top) element.focus({ preventScroll: true });
      target(state, command.ref).click();
      return done(true, 'Clicked.');
    }
    if (!isField(element) || element.readOnly || !editable.includes(element.type) ||
      typeof command.text !== 'string' || command.text.length > 8192) return done(false, 'Choose an editable text field.');
    if (window === window.top) element.focus();
    if (target(state, command.ref) !== element || element.readOnly) return done(false, 'Field changed. Take a new snapshot.');
    const options = { inputType: 'insertReplacementText', data: command.text, bubbles: true };
    if (!element.dispatchEvent(new InputEvent('beforeinput', { ...options, cancelable: true }))) return done(false, 'Field edit cancelled.');
    if (target(state, command.ref) !== element || element.readOnly) return done(false, 'Field changed. Take a new snapshot.');
    // Use the prototype setter so controlled inputs receive the same input notification.
    const prototype = element.localName === 'input' ? HTMLInputElement.prototype : HTMLTextAreaElement.prototype;
    const setter = Object.getOwnPropertyDescriptor(prototype, 'value')?.set;
    if (!setter) return done(false, 'Field changed. Take a new snapshot.');
    setter.call(element, command.text);
    element.dispatchEvent(new InputEvent('input', options));
    element.dispatchEvent(new Event('change', { bubbles: true }));
    // Embedded documents can be denied programmatic focus. Remember only the most recent field.
    state.field = document.activeElement === document.body ? command.ref : undefined;
    return done(true, 'Filled.');
  }

  function editKey(element: Field, key: PageKey) {
    if (element.readOnly) return;
    if (key === 'Enter' && element.localName === 'input') {
      element.form?.requestSubmit();
      return;
    }
    const start = element.selectionStart;
    const end = element.selectionEnd;
    if (start === null || end === null) return;
    const previous = Math.max(0, start - ((element.value.codePointAt(start - 2) ?? 0) > 65535 ? 2 : 1));
    const next = end + ((element.value.codePointAt(end) ?? 0) > 65535 ? 2 : 1);
    let at;
    switch (key) {
      case 'Home': at = 0; break;
      case 'End': at = element.value.length; break;
      case 'ArrowLeft': at = start === end ? previous : start; break;
      case 'ArrowRight': at = start === end ? next : end; break;
      case 'Backspace':
      case 'Space':
      case 'Enter': {
        const inputType = key === 'Backspace' ? 'deleteContentBackward' : key === 'Space' ? 'insertText' : 'insertLineBreak';
        const data = key === 'Backspace' ? '' : key === 'Space' ? ' ' : '\n';
        const options = { inputType, data, bubbles: true };
        if (!element.dispatchEvent(new InputEvent('beforeinput', { ...options, cancelable: true }))) return;
        if (!visible(element) || element.readOnly) return;
        element.setRangeText(data, key === 'Backspace' && start === end ? previous : start, end, 'end');
        element.dispatchEvent(new InputEvent('input', options));
        return;
      }
      default: return;
    }
    element.setSelectionRange(at, at);
  }

  function press(state: State, key: PageKey, done: Done) {
    if (!keys.includes(key)) return done(false, 'Unsupported page key.');
    const focus = document.activeElement;
    const element = focus === document.body && state.field ? target(state, state.field) : focus;
    if (!(element instanceof HTMLElement) || !visible(element)) return done(false, 'Choose a visible, non-sensitive control.');
    const options = { key: key === 'Space' ? ' ' : key, code: key, bubbles: true, cancelable: true };
    // Synthetic events do not run the browser's default action. Keep page handlers in control.
    if (element.dispatchEvent(new KeyboardEvent('keydown', options)) && visible(element)) {
      if (key === 'Tab') {
        const items = nodes(state);
        const start = Array.prototype.indexOf.call(items, element) + 1;
        for (let i = 0; i < items.length; i++) {
          const item = items[(start + i) % items.length];
          if (item.tabIndex >= 0 && controlRole(item) && visible(item)) {
            item.focus();
            break;
          }
        }
        state.field = undefined;
      } else if (isField(element) && editable.includes(element.type)) {
        editKey(element, key);
      } else if ((key === 'Enter' || key === 'Space') && element.matches('a,button,summary,input[type=checkbox],input[type=radio],input[type=submit]')) {
        element.click();
      } else {
        switch (key) {
          case 'ArrowUp': window.scrollBy(0, -40); break;
          case 'ArrowDown': window.scrollBy(0, 40); break;
          case 'ArrowLeft': window.scrollBy(-40, 0); break;
          case 'ArrowRight': window.scrollBy(40, 0); break;
          case 'PageUp': window.scrollBy(0, -window.innerHeight); break;
          case 'PageDown': case 'Space': window.scrollBy(0, window.innerHeight); break;
          case 'Home': window.scrollTo(0, 0); break;
          case 'End': window.scrollTo(0, document.documentElement.scrollHeight); break;
        }
      }
    }
    element.dispatchEvent(new KeyboardEvent('keyup', options));
    return done(true, 'Dispatched page key.');
  }

  function scroll(direction: Direction, done: Done) {
    const x = Math.round(window.innerWidth * 0.8);
    const y = Math.round(window.innerHeight * 0.8);
    switch (direction) {
      case 'up': window.scrollBy(0, -y); break;
      case 'down': window.scrollBy(0, y); break;
      case 'left': window.scrollBy(-x, 0); break;
      case 'right': window.scrollBy(x, 0); break;
      default: return done(false, 'Choose up, down, left or right.');
    }
    return done(true, 'Scrolled.');
  }

  // WebKit can report sendBeacon as "other". Never infer an initiator from a path.
  function resourceType(entry: PerformanceResourceTiming): ResourceType {
    switch (entry.initiatorType) {
      case 'beacon': case 'fetch': case 'xmlhttprequest':
      case 'img': case 'script': case 'link': case 'css':
      case 'iframe': case 'audio': case 'video': case 'font':
        return entry.initiatorType;
      default: return 'other';
    }
  }

  function countResource(trace: Trace, entry: PerformanceResourceTiming, type: ResourceType) {
    const totals = trace.network;
    if (!totals || entry.startTime < trace.start) return false;
    totals.resources++;
    totals.countsByType[type] = (totals.countsByType[type] ?? 0) + 1;
    if (!entry.responseStatus) totals.unknownStatuses++;
    else if (entry.responseStatus >= 400) totals.failedRequests++;
    totals.transferBytes += entry.transferSize || 0;
    totals.slowestResourceMs = Math.max(totals.slowestResourceMs, Math.round(entry.duration));
    return true;
  }

  // Both key parts come from finite allowlists, so even a long trace has bounded history.
  function filters(row: Resource) {
    return row.extension ? [row.type, row.extension, row.type + '.' + row.extension] : [row.type];
  }

  // Keep only coarse categories and timings. Format details only when requested.
  function remember(network: Network, entry: PerformanceResourceTiming, id: string) {
    const url = new URL(entry.name, location.href);
    const extension = url.pathname.match(/\.(css|js|mjs|jpg|jpeg|png|gif|webp|svg|json|woff2?)$/i)?.[1].toLowerCase();
    const row: Resource = {
      id, type: resourceType(entry), extension, origin: url.origin === location.origin ? 'same' : 'other',
      status: entry.responseStatus || null, durationMs: Math.round(entry.duration), transferBytes: entry.transferSize,
    };
    const observation: Observation = {
      row, startMs: Math.round(entry.startTime), decodedBytes: entry.decodedBodySize,
      dnsMs: entry.domainLookupStart ? Math.round(entry.domainLookupEnd - entry.domainLookupStart) : null,
      connectionMs: entry.connectStart ? Math.round(entry.connectEnd - entry.connectStart) : null,
      waitingMs: entry.requestStart && entry.responseStart ? Math.round(entry.responseStart - entry.requestStart) : null,
      firstByteMs: entry.responseStart ? Math.round(entry.responseStart - entry.startTime) : null,
      downloadMs: entry.responseStart ? Math.round(entry.responseEnd - entry.responseStart) : null,
    };
    if (network.rows.size >= 36) {
      const oldest = network.rows.keys().next();
      if (!oldest.done) network.rows.delete(oldest.value);
    }
    network.rows.set(id, observation);
    return observation;
  }

  function resourceDetail(state: State, id: string) {
    const network = state.network;
    if (!network) return;
    let found = network.rows.get(id);
    // A trace's first match may have left the 36 most recent entries.
    if (!found) {
      for (const observation of network.first.values()) {
        if (observation.row.id === id) { found = observation; break; }
      }
    }
    if (!found) return;
    const { row, ...timings } = found;
    return JSON.stringify({ ...row, ...timings });
  }

  function observeResources(state: State) {
    if (state.network) return state.network;
    const network: Network = { rows: new Map(), first: new Map() };
    state.network = network;
    if (window.PerformanceObserver?.supportedEntryTypes?.includes('resource')) {
      // Seed once, then use only new entries. The page can clear or fill its own timing buffer.
      const observer = new PerformanceObserver(list => consume(state, network, list.getEntries()));
      try {
        observer.observe({ entryTypes: ['resource'] });
        network.observer = observer;
      } catch {
        observer.disconnect();
      }
      if (network.observer) {
        const seed = performance.getEntriesByType?.('resource').slice(-36) ?? [];
        for (const entry of seed) remember(network, entry as PerformanceResourceTiming, nextId(state, 'r'));
      }
    }
    return network;
  }

  function consume(state: State, network: Network, entries: PerformanceEntry[]) {
    for (const raw of entries) {
      const entry = raw as PerformanceResourceTiming;
      const observation = remember(network, entry, nextId(state, 'r'));
      const trace = state.trace;
      if (!trace || !countResource(trace, entry, observation.row.type)) continue;
      for (const filter of filters(observation.row)) {
        if (network.first.has(filter)) continue;
        network.first.set(filter, observation);
        for (const pending of trace.waiting) {
          if (pending.filter === filter) pending.accept(observation.row);
        }
      }
    }
  }

  function resources(state: State, done: Done, filter?: string) {
    const network = observeResources(state);
    if (network.observer) {
      consume(state, network, network.observer.takeRecords());
    } else {
      if (!performance.getEntriesByType) return done(false, 'Resource timing is unavailable.');
      // Without observers, match consecutive snapshots by timing and occurrence.
      const requests = new Map<string, string[]>();
      network.rows.clear();
      for (const entry of (performance.getEntriesByType('resource') as PerformanceResourceTiming[]).slice(-36)) {
        const signature = [entry.startTime, entry.responseEnd, resourceType(entry), entry.transferSize].join('|');
        const ids = requests.get(signature) ?? [];
        const id = network.previous?.get(signature)?.[ids.length] ?? nextId(state, 'r');
        ids.push(id);
        requests.set(signature, ids);
        remember(network, entry, id);
      }
      network.previous = requests;
    }
    const rows = [];
    for (const { row } of network.rows.values()) {
      if (filter === undefined || filters(row).includes(filter)) rows.push(row);
    }
    return done(true, JSON.stringify(rows));
  }

  function waitResource(state: State, filter: string, done: Done) {
    const trace = state.trace;
    if (!trace) return done(false, 'Start a trace in this document first.');
    const network = state.network;
    if (!network?.observer) return done(false, 'Live resource timing is unavailable.');
    consume(state, network, network.observer.takeRecords());
    const first = network.first.get(filter);
    if (first) return done(true, JSON.stringify(first.row));

    const cancel = () => finish(false, 'Resource observation stopped.');
    const pending = { filter, accept: (row: Resource) => {
      if (document.hidden || state.url !== location.href) return cancel();
      finish(true, JSON.stringify(row));
    } };
    function finish(ok: boolean, text: string) {
      if (!trace?.waiting.delete(pending)) return;
      clearTimeout(deadline);
      trace.events.signal.removeEventListener('abort', cancel);
      done(ok, text);
    }
    const deadline = window.setTimeout(() => {
      if (network.observer) consume(state, network, network.observer.takeRecords());
      finish(false, 'No matching resource finished within 3 seconds.');
    }, 3000);
    trace.waiting.add(pending);
    trace.events.signal.addEventListener('abort', cancel, { once: true });
  }

  function trace(state: State, kind: Extract<BrowserCommand['kind'], `trace.${string}`>, done: Done) {
    if (kind === 'trace.start') {
      if (state.trace) return done(false, 'A trace is already running.');
      const network = observeResources(state);
      if (network.observer) consume(state, network, network.observer.takeRecords());
      network.first.clear();
      const trace: Trace = { start: performance.now(), clicks: 0, inputs: 0, events: new AbortController(), waiting: new Set() };
      if (network.observer || typeof performance.getEntriesByType === 'function') {
        trace.network = { resources: 0, failedRequests: 0, unknownStatuses: 0, transferBytes: 0, slowestResourceMs: 0, countsByType: {} };
      }
      const options = { capture: true, signal: trace.events.signal };
      document.addEventListener('click', () => trace.clicks++, options);
      document.addEventListener('input', () => trace.inputs++, options);
      if (window.PerformanceObserver?.supportedEntryTypes?.includes('longtask')) {
        trace.longTasks = 0;
        trace.blockingMs = 0;
        trace.longestTaskMs = 0;
        trace.observe = entries => {
          for (const entry of entries) {
            trace.longTasks = (trace.longTasks ?? 0) + 1;
            trace.blockingMs = (trace.blockingMs ?? 0) + Math.max(0, Math.round(entry.duration) - 50);
            trace.longestTaskMs = Math.max(trace.longestTaskMs ?? 0, Math.round(entry.duration));
          }
        };
        trace.observer = new PerformanceObserver(entries => trace.observe?.(entries.getEntries()));
        trace.observer.observe({ type: 'longtask' });
      }
      state.trace = trace;
      state.report = undefined;
      return done(true, 'Started a trace of this document.');
    }
    if (kind === 'trace.stop') {
      const trace = state.trace;
      if (!trace) return done(false, 'Start a trace in this document first.');
      if (trace.observer) {
        trace.observe?.(trace.observer.takeRecords());
        trace.observer.disconnect();
      }
      const network = state.network;
      if (network?.observer) consume(state, network, network.observer.takeRecords());
      else for (const raw of performance.getEntriesByType?.('resource') ?? []) {
        const entry = raw as PerformanceResourceTiming;
        countResource(trace, entry, resourceType(entry));
      }
      trace.events.abort();
      state.report = JSON.stringify({
        elapsedMs: Math.round(performance.now() - trace.start), clicks: trace.clicks, inputs: trace.inputs,
        longTasks: trace.longTasks, blockingMs: trace.blockingMs, longestTaskMs: trace.longestTaskMs,
        ...trace.network,
      });
      state.trace = undefined;
      return done(true, 'Trace stopped.');
    }
    if (!state.report) return done(false, 'Start and stop a trace in this document first.');
    return done(true, state.report);
  }

  // Compile in the document realm without closing over the runner or its message port.
  // Choose expression or statement syntax before invoking anything. Never retry a call.
  function evaluate(state: State, expression: string, done: Done) {
    if (typeof expression !== 'string' || !expression.trim() || expression.includes('\0') ||
      expression.length > 4096 || new Blob([expression]).size > 4096) {
      return done(false, 'Provide JavaScript up to 4096 UTF-8 bytes.');
    }
    function compile(body: string): () => Promise<unknown> {
      return new Function('"use strict"; return (async () => {\n' + body + '\n})();') as () => Promise<unknown>;
    }
    let execute: () => Promise<unknown>;
    try {
      try {
        execute = compile('return (\n' + expression + '\n);');
      } catch (error) {
        if (!(error instanceof SyntaxError)) throw error;
        execute = compile(expression);
      }
    } catch (error) {
      return done(false, error instanceof SyntaxError ? 'Invalid JavaScript syntax.' : 'This document does not allow JavaScript evaluation.');
    }

    let settled = false;
    const cancel = () => finish(false, 'Document changed during JavaScript evaluation.');
    function finish(ok: boolean, text: string) {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      state.life.signal.removeEventListener('abort', cancel);
      if (document.hidden || state.url !== location.href || state.life.signal.aborted) {
        done(false, 'Document changed during JavaScript evaluation.');
      } else done(ok, text);
    }
    const timer = window.setTimeout(() => finish(false, 'No result in 3 seconds. Code may still run. Check before retrying.'), 3000);
    state.life.signal.addEventListener('abort', cancel, { once: true });
    const failed = () => finish(false, 'JavaScript threw or rejected. Check the page before retrying.');
    try {
      void execute().then(value => {
        if (settled) return;
        try {
          let budget = 8192;
          const json = JSON.stringify(value ?? null, function (this: unknown, key, item: unknown) {
            // Stop large results before allocating the entire encoded string.
            budget -= 1 + (Array.isArray(this) ? 0 : key.length) + (typeof item === 'string' ? item.length : 0);
            if (budget < 0 || item instanceof Node || item === window || typeof item === 'function' ||
              typeof item === 'symbol') throw new TypeError();
            return item;
          });
          if (json && json.length <= 8192) return finish(true, json);
        } catch { /* Do not reflect exception text from the page. */ }
        finish(false, 'Return JSON data up to 8192 characters. Select fewer fields or rows.');
      }, failed);
    } catch { failed(); }
  }

  function run(command: BrowserCommand, done: Done) {
    try {
      if (command.kind === 'detach') {
        detach(host[key]);
        return done(true, 'Detached.');
      }
      if (!document.body || document.hidden) return done(false, 'Wait for the page to become visible.');
      if (command.kind === 'evaluate' && host[key]?.url !== location.href) {
        return done(false, 'Take a snapshot of the visible tab first.');
      }
      const state = current();
      switch (command.kind) {
        case 'snapshot': {
          listen(state);
          observeResources(state);
          const snapshot = read(state);
          return snapshot ? done(true, snapshot) : wait(state, undefined, done);
        }
        case 'find':
        case 'wait': {
          const query = typeof command.text === 'string' && compact(command.text).toLowerCase();
          if (!query || query.length > 512) return done(false, 'Provide a short text to match.');
          if (command.kind === 'wait') return wait(state, query, done);
          return done(true, read(state, query) || 'No visible matches.');
        }
        case 'click':
        case 'fill': return interact(state, command, done);
        case 'press': return press(state, command.key, done);
        case 'scroll': return scroll(command.direction, done);
        case 'console':
          listen(state);
          return done(true, JSON.stringify(state.errors));
        case 'evaluate': return evaluate(state, command.expression, done);
        case 'network.list': return resources(state, done, command.filter);
        case 'network.wait': return waitResource(state, command.filter, done);
        case 'network.get': {
          const resource = resourceDetail(state, command.id);
          return resource ? done(true, resource) : done(false, 'List the resources in this document first.');
        }
        case 'trace.start':
        case 'trace.stop':
        case 'trace.analyze': return trace(state, command.kind, done);
        case 'heap.snapshot': {
          const { memory } = performance as Performance & {
            memory?: { usedJSHeapSize: number; totalJSHeapSize: number; jsHeapSizeLimit: number };
          };
          const report = {
            jsHeapAvailable: Number.isFinite(memory?.usedJSHeapSize),
            elements: document.getElementsByTagName('*').length, frames: window.frames.length,
          };
          if (memory && report.jsHeapAvailable) {
            const { usedJSHeapSize, totalJSHeapSize, jsHeapSizeLimit } = memory;
            Object.assign(report, { usedJSHeapSize, totalJSHeapSize, jsHeapSizeLimit });
          }
          return done(true, JSON.stringify(report));
        }
        default: return done(false, 'Unsupported Browser command.');
      }
    } catch {
      return done(false, 'Page changed. Take a new snapshot.');
    }
  }

  // Find in page belongs to the UI port, independently of agent control and evaluation.
  // Search runs of inline text. A match can span formatting but not separate paragraphs.
  function pageMatches(query: string, requested: number) {
    const literal = query.replace(/[.*+?^${}()|[\]\\]/g, '\\$&').replace(/\s+/g, '\\s+');
    const pattern = new RegExp(literal, 'giu');
    const marks: Range[] = [];
    const parts: { node: Text; start: number }[] = [];
    let active: Range | undefined;
    let total = 0;
    let run = '';
    function flush() {
      if (!run) return;
      let part = 0;
      for (const match of run.matchAll(pattern)) {
        const index = total++;
        // Bound the paint work, but keep counting and allow navigation to every match.
        if (marks.length >= 2000 && requested >= 0 && index !== requested) continue;
        const end = match.index + match[0].length;
        while (parts[part + 1]?.start <= match.index) part++;
        const range = document.createRange();
        range.setStart(parts[part].node, match.index - parts[part].start);
        while (parts[part + 1]?.start < end) part++;
        range.setEnd(parts[part].node, end - parts[part].start);
        if (marks.length < 2000) marks.push(range);
        if (index === requested || requested < 0) active = range;
      }
      parts.length = 0;
      run = '';
    }
    function visit(node: Node) {
      if (node instanceof Text && node.length) {
        parts.push({ node, start: run.length });
        run += node.data;
      } else if (node instanceof Element) {
        if (node.matches('script,style,noscript,template,input,textarea,select,[hidden],[inert]')) return;
        const style = getComputedStyle(node);
        if (style.display === 'none' || style.contentVisibility === 'hidden' || style.visibility === 'hidden' ||
          style.visibility === 'collapse' || style.opacity === '0') return;
        const block = node.localName === 'br' || (style.display && !['inline', 'contents'].includes(style.display));
        if (block) flush();
        if (node instanceof HTMLDetailsElement && !node.open) {
          const summary = node.querySelector(':scope > summary');
          if (summary) visit(summary);
        } else {
          for (let child = node.firstChild; child; child = child.nextSibling) visit(child);
        }
        if (block) flush();
      }
    }
    visit(document.body);
    flush();
    const current = requested < 0 ? total : requested < total ? requested + 1 : Math.min(total, 1);
    return { marks, active: active ?? marks[0], current, total };
  }

  // Custom highlights paint actual text ranges without wrapping or editing page nodes.
  function markPage(active: Range, marks: Range[]) {
    if (window.CSS?.highlights && typeof Highlight === 'function' && 'adoptedStyleSheets' in document) {
      const name = 'vis-find-' + nonce();
      const sheet = new CSSStyleSheet();
      sheet.replaceSync(
        '::highlight(' + name + ') { color: MarkText; background-color: Mark }' +
        '::highlight(' + name + '-active) { color: HighlightText; background-color: Highlight }'
      );
      document.adoptedStyleSheets = [...document.adoptedStyleSheets, sheet];
      CSS.highlights.set(name, new Highlight(...marks.filter(mark => mark !== active)));
      CSS.highlights.set(name + '-active', new Highlight(active));
      return () => {
        CSS.highlights.delete(name);
        CSS.highlights.delete(name + '-active');
        document.adoptedStyleSheets = document.adoptedStyleSheets.filter(item => item !== sheet);
      };
    }
    const selection = document.getSelection();
    selection?.removeAllRanges();
    selection?.addRange(active);
    return () => {
      if (selection?.rangeCount && selection.getRangeAt(0) === active) selection.removeAllRanges();
    };
  }

  const origin = document.currentScript?.dataset.visParent;
  const allowEvaluation = document.currentScript?.hasAttribute('data-vis-evaluate');
  if (origin && /^https?:\/\//.test(origin) && window.parent !== window) {
    const reportHistory = () => {
      const icon = document.querySelector<HTMLLinkElement>('link[rel~="icon" i]')?.href;
      window.parent.postMessage({ kind: 'vis.history', url: location.href, title: document.title.slice(0, 256), icon }, origin);
    };
    if (document.readyState === 'loading') window.addEventListener('DOMContentLoaded', reportHistory, { once: true });
    else reportHistory();
    let port: MessagePort | undefined;
    let search: { query: string; current: number; clear: () => void } | undefined;
    function clearSearch() {
      search?.clear();
      search = undefined;
    }
    function findInPage(command: BrowserUiCommand, done: Done) {
      if (typeof command.text !== 'string' || typeof command.backwards !== 'boolean') return done(false, 'Invalid search.');
      const query = compact(command.text);
      const previous = search?.query === query ? search.current : 0;
      clearSearch();
      if (!query) return done(true, JSON.stringify({ found: false, current: 0, total: 0 }));
      if (!document.body || document.hidden) return done(false, 'Wait for the page to become visible.');
      const { marks, active, current, total } = pageMatches(query, command.backwards ? Math.max(-1, previous - 2) : previous);
      if (active) {
        search = { query, current, clear: markPage(active, marks) };
        active.startContainer.parentElement?.scrollIntoView({ block: 'nearest', inline: 'nearest', behavior: 'instant' });
        const rect = active.getBoundingClientRect?.();
        if (rect && (rect.top < 0 || rect.bottom > innerHeight)) window.scrollBy(0, rect.top - innerHeight / 2);
      }
      return done(true, JSON.stringify({ found: !!active, current, total }));
    }
    let closePicker: (() => void) | undefined;
    window.addEventListener('pagehide', () => {
      clearSearch();
      closePicker?.();
    });
    window.addEventListener('message', event => {
      if (event.source !== window.parent || event.origin !== origin || event.data?.kind !== 'vis.annotate' || !event.ports[0]) return;
      closePicker?.();
      const channel = event.ports[0];
      let stop: (() => void) | undefined;
      closePicker = () => {
        stop?.();
        channel.close();
        closePicker = undefined;
      };
      channel.onmessage = ({ data }: MessageEvent<Picker>) => {
        if (!data?.active) return closePicker?.();
        stop?.();
        stop = installPicker(data, pick => channel.postMessage(pick));
      };
      channel.postMessage({ kind: 'ready' });
    });
    window.addEventListener('message', event => {
      if (event.source !== window.parent || event.origin !== origin || event.data?.kind !== 'vis.browser' || !event.ports[0]) return;
      if (port) {
        clearSearch();
        port.close();
        detach(host[key]);
      }
      port = event.ports[0];
      const reply = port;
      port.onmessage = ({ data }: MessageEvent<{ id: string; command: BrowserCommand | BrowserUiCommand }>) => {
        if (port !== reply || typeof data?.id !== 'string') return;
        const done: Done = (ok, text) => reply.postMessage({ kind: 'browser', id: data.id, ok, text });
        if (data.command?.kind === 'find-in-page') {
          try { findInPage(data.command, done); }
          catch { done(false, 'The page changed. Search again.'); }
          return;
        }
        if (data.command?.kind === 'evaluate' && !allowEvaluation) {
          reply.postMessage({ kind: 'browser', id: data.id, ok: false, text: 'This site did not enable data-vis-evaluate.' });
          return;
        }
        run(data.command, done);
        if (data.command?.kind === 'detach') {
          clearSearch();
          reply.close();
          port = undefined;
        }
      };
    });
  }
  return run;
}
