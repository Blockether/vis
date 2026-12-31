import type { BrowserComment } from './BrowserComments';

// Keep query strings, fragments and page HTML out of the draft.
export function describe({ url, label, path, comment }: BrowserComment) {
  const quote = (text: string) => JSON.stringify(text.replace(/[\u200b-\u200f\u2028-\u202e\u2066-\u2069]/g, ''));
  const page = new URL(url);
  return ['Browser feedback', '- ' + quote(page.origin + page.pathname) + ' ' + quote(label) + ' ' + quote(path),
    '  Comment: ' + quote(comment)].join('\n');
}

export function saveNote(notes: BrowserComment[], draft: BrowserComment) {
  const comment = draft.comment.trim();
  if (!comment) return notes;
  const note = { ...draft, comment };
  return notes.some(item => item.id === note.id)
    ? notes.map(item => item.id === note.id ? note : item)
    : [...notes, note];
}
