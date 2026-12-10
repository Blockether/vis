import type { CouncilRequest } from './types';

/** Full Council text in arrival order, or the entry from an older gateway. */
export function councilRequestContent(council?: CouncilRequest): string | undefined {
  return council?.entries?.length ? council.entries.map(({ content }) => content).join('\n\n') : council?.content;
}

/** The sender of a Council message: the title of its session, or its short id. */
export function councilSender(council?: CouncilRequest): { short: string; full: string } | undefined {
  if (!council) return undefined;
  const full = council.author_title?.trim() || council.author_session_id?.slice(0, 8) || '';
  if (!full) return undefined;
  return { short: shortTitle(full), full };
}

/** At most 20 characters, cut after a whole word when the title is longer. */
export function shortTitle(title: string, max = 20): string {
  if (title.length <= max) return title;
  let cut = '';
  for (const word of title.split(/\s+/)) {
    const next = cut ? `${cut} ${word}` : word;
    if (next.length > max - 1) break;
    cut = next;
  }
  return `${cut || title.slice(0, max - 1)}…`;
}
