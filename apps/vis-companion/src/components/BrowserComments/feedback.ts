import type { BrowserComment } from './BrowserComments';
import { cssName, fields } from './annotation-styles';

// Send only reviewed notes. Keep query strings, fragments and page HTML out of the draft.
export function clean(text: string) {
  return text.replace(/[\u200b-\u200f\u2028-\u202e\u2066-\u2069]/g, '');
}

export function describe(notes: BrowserComment[]) {
  const quote = (text: string) => JSON.stringify(clean(text));
  return ['Browser feedback', ...notes.map(({ url, label, path, comment, changes, extra }) => {
    const page = new URL(url);
    const lines = ['- ' + quote(page.origin + page.pathname) + ' ' + quote(label) + ' ' + quote(path)];
    for (const key of fields) {
      const value = changes?.[key];
      if (value) lines.push('  ' + quote(cssName(key) + ': ' + value));
    }
    for (const member of extra ?? []) lines.push('  Also selected: ' + quote(member.label) + ' ' + quote(member.path));
    if (comment) lines.push('  Comment: ' + quote(comment));
    return lines.join('\n');
  })].join('\n');
}
