const NOTE_LIMIT = 240;
/** A table, fence, heading, list, quote or rule: it does not read as one line of prose. */
const BLOCK = /^\s*(?:\||```|~~~|#{1,6}\s|[-*+]\s|\d+[.)]\s|>|-{3,}\s*$)/;

/** The first plain paragraph of an answer, cut at a word and never inside a code span. */
export function goalNote(markdown: string): string | undefined {
  const paragraph = markdown.replace(/^(```|~~~)[\s\S]*?^\1.*$/gm, '').split(/\n\s*\n/)
    .find((block) => block.trim() && !BLOCK.test(block));
  const text = paragraph?.trim().replace(/\s+/g, ' ');
  if (!text || text.length <= NOTE_LIMIT) return text;
  let cut = text.slice(0, NOTE_LIMIT).replace(/\s+\S*$/, '');
  if (cut.split('`').length % 2 === 0) cut = cut.slice(0, cut.lastIndexOf('`')).trimEnd();
  return `${cut}…`;
}
