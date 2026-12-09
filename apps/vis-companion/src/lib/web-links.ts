/**
 * A LINK TO GITHUB SHOWS WHAT IT NAMES, NOT ITS WHOLE URL.
 *
 * `owner/repo`, `owner/repo#12` for an issue or a pull request, `owner/repo@1a2b3c4` for
 * a commit, and `name · L12` for a file. The link keeps its target. A label that the
 * writer chose stays; only a label that repeats the URL gets the short one.
 */

const GITHUB_HOSTS = new Set(['github.com', 'www.github.com']);

/** `L12` or `L12-L30` after a `#`. */
function lines(hash: string): string {
  const match = /^#L(\d+)(?:-L(\d+))?$/.exec(hash);
  if (!match) return '';
  return match[2] && match[2] !== match[1] ? ` · L${match[1]}-${match[2]}` : ` · L${match[1]}`;
}

function decode(part: string): string {
  try {
    return decodeURIComponent(part);
  } catch {
    return part;
  }
}

/** Whether `href` points at GitHub. */
export function isGitHubUrl(href: string): boolean {
  try {
    const url = new URL(href);
    return /^https?:$/.test(url.protocol) && GITHUB_HOSTS.has(url.hostname.toLowerCase());
  } catch {
    return false;
  }
}

/** The short name of a GitHub URL, or `null` when it is not one or names nothing short. */
export function gitHubLabel(href: string): string | null {
  if (!isGitHubUrl(href)) return null;
  const url = new URL(href);
  const parts = url.pathname.split('/').filter(Boolean).map(decode);
  if (parts.length === 0) return null;
  const [owner, repo, section, ...rest] = parts;
  if (!repo) return owner;
  const name = `${owner}/${repo.replace(/\.git$/, '')}`;
  if (!section) return name;
  if ((section === 'issues' || section === 'pull' || section === 'discussions') && /^\d+$/.test(rest[0] ?? ''))
    return `${name}#${rest[0]}`;
  if (section === 'commit' && /^[0-9a-f]{7,40}$/i.test(rest[0] ?? '')) return `${name}@${rest[0].slice(0, 7)}`;
  if (section === 'releases' && rest[0] === 'tag' && rest[1]) return `${name}@${rest[1]}`;
  if ((section === 'blob' || section === 'tree') && rest.length >= 2) {
    const file = rest[rest.length - 1];
    return section === 'tree' ? `${repo}/${rest.slice(1).join('/')}` : `${file}${lines(url.hash)}`;
  }
  if (section === 'compare' && rest[0]) return `${name}@${rest.join('/')}`;
  return name;
}

/** Whether a link label only repeats its target, so a shorter label can replace it. */
export function repeatsUrl(label: string, href: string): boolean {
  const bare = (s: string) => s.trim().replace(/^<|>$/g, '').replace(/^https?:\/\//i, '').replace(/\/$/, '');
  return bare(label) === bare(href);
}
