/**
 * A MARKDOWN LINK TO A FILE SHOWS A SHORT LABEL, `name · L12`, LIKE A FILE CHIP.
 *
 * The target is a file URL, an absolute path or a relative path. The short label replaces
 * the label only when the label names the same file. The target never changes. The TUI
 * uses the same rule, and `contract/fixtures/file-links.json` holds the cases of both clients.
 */

type Lines = [number, number | null];

/** `L12`, `L12-L30` or `L12-30` after a `#`. */
function anchorLines(fragment: string): Lines | null {
  const match = /^L(\d+)(?:-L?(\d+))?$/.exec(fragment);
  return match ? [Number(match[1]), match[2] ? Number(match[2]) : null] : null;
}

/** `path:12`, `path:12:5` or `path:12-30`. */
function colonLines(s: string): [string, Lines] | null {
  const range = /^(.*):(\d+)-(\d+)$/.exec(s);
  if (range) return [range[1], [Number(range[2]), Number(range[3])]];
  const column = /^(.*):(\d+):(\d+)$/.exec(s);
  if (column) return [column[1], [Number(column[2]), null]];
  const line = /^(.*):(\d+)$/.exec(s);
  return line ? [line[1], [Number(line[2]), null]] : null;
}

function splitLines(s: string): [string, Lines | null] {
  const hash = s.lastIndexOf('#');
  if (hash >= 0) return [s.slice(0, hash), anchorLines(s.slice(hash + 1))];
  return colonLines(s) ?? [s, null];
}

/** A URL scheme such as `https:`; `a.rs:12` is a path with a line. */
const SCHEME = /^[A-Za-z][A-Za-z0-9+.-]*:(?!\d)/;

/** Resolve a file on the session host and its optional line range. */
function fileTarget(raw: string): [string, Lines | null] | null {
  let text = raw.trim();
  if (/^attachment:/i.test(text)) return null;
  if (/^file:\/\/\/./i.test(text)) text = text.slice(7);
  else if (!text || /^[#?]/.test(text) || text.startsWith('//') || SCHEME.test(text)) return null;
  const [encoded, lines] = splitLines(text);
  try {
    const path = decodeURIComponent(encoded).replace(/^\.\//, '');
    return path && !path.endsWith('/') ? [path, lines] : null;
  } catch {
    return null;
  }
}

export function fileLocation(href: string) {
  const target = fileTarget(href);
  return target && { path: target[0], line: target[1]?.[0] };
}

/** The short label of a link to `href` whose label reads `label`, or `null` to keep it. */
export function fileLinkLabel(href: string, label: string): string | null {
  const target = fileTarget(href);
  const named = fileTarget(label.trim().replace(/^`+|`+$/g, ''));
  if (!target || !named) return null;
  const [path, lines] = target;
  if (path !== named[0] && !path.endsWith(`/${named[0]}`)) return null;
  const name = path.slice(path.lastIndexOf('/') + 1);
  const [start, end] = lines ?? named[1] ?? [null, null];
  if (start === null) return name;
  return end !== null && end > start ? `${name} · L${start}-${end}` : `${name} · L${start}`;
}

