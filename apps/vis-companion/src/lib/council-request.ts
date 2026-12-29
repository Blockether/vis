import type { TurnCouncil, TurnCouncilEntry } from './wire.generated';

/** Full Council text in arrival order: all entries of a batch, or the one entry. */
export function councilRequestContent(council?: TurnCouncil): string | undefined {
  return council?.entries?.length ? council.entries.map(({ content }) => content).join('\n\n') : council?.content;
}

/** The sender of a Council message: the title of its session, else its author label, else its short id. */
export function councilSender(council?: TurnCouncil | TurnCouncilEntry, label?: string): { short: string; full: string } {
  const full = council?.author_title?.trim() || label || council?.author_session_id?.slice(0, 8) || 'Council';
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
