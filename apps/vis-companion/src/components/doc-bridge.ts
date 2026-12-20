import { attachmentBytes, isPdfMedia } from '../lib/artifacts';
import { VIEW_AGENT_NOTE_MAX } from '../lib/view';

// A PDF or an HTML page is a DOCUMENT, not a picture and not data: nothing in it
// is worth spending a model's context on, so `attach` clamps it to
// `audience: "user"` and emits a ````vis-doc` fence with five header lines
// (summary / host path / mime / name / size) and NO payload. The TUI opens the
// host file in the system viewer; this component is the app's half.
//
// THE DOCUMENT APPEARS ONCE. The fence and the attachment rail describe the same
// artifact, so painting a card for the fence AND a tile for the attachment put
// two boxes for one file in the turn. The attachment tile is the one that can
// open the bytes, so it is the only one: `ChatContent` renders
// nothing for the fence itself.

/**
 * An attached page is UNTRUSTED markup, so it is never mounted in the app's own
 * document: it renders in an iframe, which is a separate document with its own
 * CSS scope — a `body { background: red }` in the artifact cannot reach a single
 * pixel of the app around it.
 *
 * The `sandbox` attribute is what makes that isolation a SECURITY boundary
 * rather than a styling one, and the danger is a COMBINATION, not a flag:
 * a blob: URL inherits the app's origin, so `allow-same-origin` would hand the
 * artifact the app's storage, the gateway's bearer token and the ability to
 * strip its own sandbox. It is never granted, to any media type. Two more
 * capabilities stay off because they act on the app AROUND the frame rather
 * than inside it: `allow-top-navigation`, which would yank the user off the
 * companion, and `allow-popups`, which would open windows behind it. Its
 * `allow-popups-to-escape-sandbox` partner is worse: an unsandboxed popup can
 * open the page's own app-origin blob: URL, and it can rewrite the companion
 * through `window.opener`. A link leaves through the app instead (`DOC_LINK_BRIDGE`).
 *
 * `allow-scripts` IS GRANTED, to every document and with nothing to press
 * first. The frame is the boundary; the capabilities withheld above are what
 * that boundary means. A script with no origin, no top-level navigation and no
 * popups can paint its own document and reach nothing else — and a page that
 * only half renders is not the artifact the reader was handed. The cost is
 * LIVENESS, not privilege: a sandboxed blob: frame is same-site, so a page that
 * loops takes the app's web process with it and the app has to be relaunched.
 *
 * A PDF is the exception that is not one: `allow-scripts` there runs Chromium's
 * built-in viewer, which refuses to paint without it, never the artifact.
 */
export function docSandbox(mime: string | undefined): string {
  if (isPdfMedia(mime)) return 'allow-scripts';
  return 'allow-scripts allow-forms allow-modals allow-pointer-lock allow-downloads';
}

/** The message a framed page sends when the reader follows one of its links. */
const DOC_LINK_MESSAGE = 'vis-doc-open';

/** The message a framed page sends when one of its own scripts fails. */
const DOC_ERROR_MESSAGE = 'vis-doc-error';

/** The message a framed page sends when it gives the model a new note. */
const DOC_NOTE_MESSAGE = 'vis-doc-agent-note';

/** The schemes a framed page can hand to the browser: web pages and mail. */
const OPENABLE_SCHEMES = new Set(['http:', 'https:', 'mailto:']);

/**
 * THE WAY OUT OF THE FRAME FOR A LINK (#382). A report links to Jira, Gerrit and
 * Jenkins; inside the sandbox such a link either loads the site in the frame, where
 * `X-Frame-Options` paints it blank, or asks for a popup that the sandbox refuses.
 *
 * This script runs first in the framed page. It takes each followed link and each
 * `window.open`, and it posts the absolute URL to the app. `DocFrame` opens it as
 * any external link: a new `noopener` tab, or the system browser on the desktop.
 * A link to `#section` stays in the page, and a page that prevents the click keeps it.
 *
 * THE PAGE'S OWN ERRORS LEAVE TOO (#418). The frame has no origin, so a page that
 * reads `localStorage`, `sessionStorage` or `document.cookie` gets a SecurityError.
 * A single-file application often reads them before it paints, and it then stops
 * with an empty body. The script puts an in-memory stand-in in place of each store
 * that the browser refuses, so such a page still runs. The stand-in lives only as
 * long as the frame, and it gives the page no access outside the frame. Each
 * uncaught error or rejection still goes to the app, which shows it over the frame.
 *
 * THE PAGE CAN TELL THE MODEL WHAT IT SHOWS. `vis.setAgentNote(text)` sends the text
 * to the app, and the app saves it on the gateway as the note of this page. The model
 * reads the latest note with the next user message. A blank text removes the note.
 *
 * The source has no `<` and no `&`, so it is also well-formed inside an XHTML page.
 */
export const DOC_LINK_BRIDGE = `(function (w) {
  var d = w.document;
  function memory() {
    var items = Object.create(null);
    return {
      get length() { return Object.keys(items).length; },
      key: function (i) { var k = Object.keys(items)[i]; return k === undefined ? null : k; },
      getItem: function (k) { k = String(k); return k in items ? items[k] : null; },
      setItem: function (k, v) { items[String(k)] = String(v); },
      removeItem: function (k) { delete items[String(k)]; },
      clear: function () { items = Object.create(null); }
    };
  }
  function stand(name) {
    try { w[name]; return; } catch (e) {}
    try { Object.defineProperty(w, name, { value: memory(), configurable: true }); } catch (e) {}
  }
  stand('localStorage');
  stand('sessionStorage');
  try { d.cookie; } catch (e) {
    var jar = Object.create(null);
    try {
      Object.defineProperty(d, 'cookie', {
        configurable: true,
        get: function () {
          return Object.keys(jar).map(function (k) { return k + '=' + jar[k]; }).join('; ');
        },
        set: function (raw) {
          var text = String(raw), pair = text.split(';')[0], at = pair.indexOf('=');
          var name = (at === -1 ? '' : pair.slice(0, at)).trim();
          if (/;\\s*max-age\\s*=\\s*(0|-)/i.test(text)) delete jar[name];
          else jar[name] = (at === -1 ? pair : pair.slice(at + 1)).trim();
        }
      });
    } catch (e) {}
  }
  function fault(message) {
    w.parent.postMessage({ type: '${DOC_ERROR_MESSAGE}', message: String(message).slice(0, 300) }, '*');
  }
  w.addEventListener('error', function (e) { fault(e.message || e.error); });
  w.addEventListener('unhandledrejection', function (e) {
    var r = e.reason;
    fault(r instanceof w.Error ? r.name + ': ' + r.message : r);
  });
  function send(raw) {
    var href;
    try { href = new URL(String(raw), d.baseURI).href; } catch (e) { return false; }
    if (!/^(https?|mailto):/i.test(href)) return false;
    w.parent.postMessage({ type: '${DOC_LINK_MESSAGE}', href: href }, '*');
    return true;
  }
  function claim(e) {
    if (e.defaultPrevented || e.button > 1) return;
    var a = e.target instanceof w.Element ? e.target.closest('a[href], area[href]') : null;
    if (!a) return;
    var raw = a.getAttribute('href');
    if (!raw || raw.charAt(0) === '#') return;
    if (send(raw)) e.preventDefault();
  }
  w.addEventListener('click', claim);
  w.addEventListener('auxclick', claim);
  w.open = function (raw) { if (raw) send(raw); return null; };
  function note(text) {
    if (typeof text !== 'string') throw new w.TypeError('vis.setAgentNote needs a string');
    if (text.length > ${VIEW_AGENT_NOTE_MAX}) {
      throw new w.RangeError('vis.setAgentNote takes at most ${VIEW_AGENT_NOTE_MAX} characters');
    }
    w.parent.postMessage({ type: '${DOC_NOTE_MESSAGE}', text: text }, '*');
  }
  w.vis = { setAgentNote: note };
})(window);`;

/**
 * The page's bytes with `DOC_LINK_BRIDGE` as its first script: just inside
 * `<head>`, else inside `<html>`, else after the doctype, else at the start.
 * The scan reads bytes, so the page keeps its own encoding. A UTF-16 page has
 * no ASCII markup to find and stays as it is.
 */
export function withDocLinkBridge(bytes: Uint8Array): Uint8Array {
  if (bytes[0] === 0xfe && bytes[1] === 0xff) return bytes;
  if (bytes[0] === 0xff && bytes[1] === 0xfe) return bytes;
  const head = new TextDecoder('latin1').decode(bytes.subarray(0, 8192));
  const tag =
    /<head(\s[^>]*)?>/i.exec(head) ?? /<html(\s[^>]*)?>/i.exec(head) ?? /<!doctype[^>]*>/i.exec(head);
  const bom = bytes[0] === 0xef && bytes[1] === 0xbb && bytes[2] === 0xbf ? 3 : 0;
  const at = tag ? tag.index + tag[0].length : bom;
  const script = new TextEncoder().encode(`<script>${DOC_LINK_BRIDGE}</script>`);
  const out = new Uint8Array(bytes.length + script.length);
  out.set(bytes.subarray(0, at), 0);
  out.set(script, at);
  out.set(bytes.subarray(at), at + script.length);
  return out;
}

/** The URL that a framed page asked the app to open, or null for any other message. */
export function docLinkHref(data: unknown): string | null {
  if (typeof data !== 'object' || data === null) return null;
  const { type, href } = data as { type?: unknown; href?: unknown };
  if (type !== DOC_LINK_MESSAGE || typeof href !== 'string') return null;
  try {
    const url = new URL(href);
    return OPENABLE_SCHEMES.has(url.protocol) ? url.href : null;
  } catch {
    return null;
  }
}

/** The error that a framed page reported, or null for any other message. */
export function docErrorText(data: unknown): string | null {
  if (typeof data !== 'object' || data === null) return null;
  const { type, message } = data as { type?: unknown; message?: unknown };
  if (type !== DOC_ERROR_MESSAGE || typeof message !== 'string' || !message.trim()) return null;
  return message.trim().slice(0, 300);
}

/** The note that a framed page gave the model, or null for any other message. */
export function docAgentNote(data: unknown): string | null {
  if (typeof data !== 'object' || data === null) return null;
  const { type, text } = data as { type?: unknown; text?: unknown };
  if (type !== DOC_NOTE_MESSAGE || typeof text !== 'string') return null;
  return text.length > VIEW_AGENT_NOTE_MAX ? null : text;
}

/**
 * `4 documents · 31.4KB` — what a stack is, said once above it.
 *
 * It counts ARTIFACTS, never cuts: the rail hands it one head per name
 * (`collapseAttachmentVersions`), so a note saved a second time is one document
 * of its newest weight instead of "2 documents" of both weights added together.
 *
 * The weight is claimed only when every document reported one, exactly as
 * `mediaSummary` claims a gallery's: a partial total is a wrong number, not a
 * smaller one.
 */
export function docStackSummary(docs: { size?: number }[]): string {
  const things = `${docs.length} ${docs.length === 1 ? 'document' : 'documents'}`;
  const total = docs.every((doc) => typeof doc.size === 'number')
    ? attachmentBytes(docs.reduce((sum, doc) => sum + (doc.size ?? 0), 0))
    : '';
  return total ? `${things} · ${total}` : things;
}
