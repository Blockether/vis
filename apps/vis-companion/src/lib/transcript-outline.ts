/**
 * One line for each turn of a session: the words that opened it, the start of its
 * answer and its state. Also finds the turn rows of a transcript column.
 */
import { plainMarkdown } from './markdown-source';
import { councilRequestContent } from './council-request';
import { parseUserMessage } from './paste';
import type { ContentBlock, RequestKind, TurnCouncil } from './wire.generated';

/** One turn in the outline. */
export interface OutlineEntry {
  /** The turn's id, as the transcript wears it in `data-turn-id`. */
  id: string;
  /** The words that opened the turn, on one line. */
  label: string;
  /** The start of the turn's answer as plain text on one line, or `''` without an answer. */
  answer: string;
  /** The state of the turn's answer, or `null` when the turn does not give one. */
  status: OutlineStatus | null;
  /** The turn answered a Council message, not a prompt from the reader. */
  isCouncil: boolean;
  isCouncilNote?: true;
}

/** The state of a turn's answer, as the outline preview names it. */
export type OutlineStatus = 'done' | 'running' | 'queued' | 'waiting' | 'cancelled' | 'interrupted' | 'forked' | 'failed';

/** A narrow screen. */
export const NARROW_SCREEN = '(width < 40rem)';

/** Where a jump puts the top of a turn, below the top edge of the scroller. */
export const JUMP_MARGIN = 16;

/** The longest label that is kept. The row truncates long before this. */
const LABEL_MAX = 160;

/**
 * The longest paste, in characters, that a label reads as its words. A longer paste,
 * such as a log or a file, reads as its summary: `[Pasted: 60 lines, 1.1KB]`.
 */
const SHORT_PASTE_MAX = 500;

/** The token that the composer puts in a prompt for each image, such as `[IMAGE:abcdefghijkl]`. */
const IMAGE_TOKEN = /\[IMAGE:[a-z]{12}\]/i;

/** The longest answer excerpt that is kept. The preview clamps it to a few lines. */
const ANSWER_MAX = 400;

/**
 * The longest part of an answer that the excerpt reads. Markdown marks make the
 * source longer than its words, so it is longer than `ANSWER_MAX`.
 */
const ANSWER_SOURCE_MAX = 4 * ANSWER_MAX;

/** A line that opens or closes a fenced code block. */
const FENCE_LINE = /^\s{0,3}(`{3,}|~{3,})/;

/** A line that only divides: a thematic break, a heading rule or the rule of a table. */
const DIVIDER_LINE = /^(?:[\s|:=-]*[-=][\s|:=-]*|\s*(?:[*_]\s*){3,})$/;

/** The marks that open a Markdown line: quotes, headings, list items and task boxes. */
const LINE_MARKS = /^(?:\s*(?:>|#{1,6}(?=\s)|[-*+](?=\s)|\d{1,9}[.)](?=\s)|\[[ xX]\](?=\s)))+\s*/;

/**
 * The marks inside a Markdown line. A code span keeps its code, a link or an image
 * keeps its text, an autolink keeps its address and emphasis keeps its words.
 */
const INLINE_MARKS =
  /(`+)(.*?)\1|!?\[([^\]]*)\]\([^)]*\)|<((?:https?|mailto):[^>\s]*)>|\*(?=\S)([^*]*?\S)\*(?!\w)|\*\*|__|~~/g;

/** A character that a backslash keeps from being a Markdown mark. */
const ESCAPED = /\\([\\`*_{}[\]()#+.!|>~-])/g;

/**
 * An escaped character waits in the private use area while the marks go, so that no
 * mark pattern can read it. `KEPT_MARK` finds it again.
 */
const KEPT = 0xe000;
const KEPT_MARK = /[\ue000-\ue07f]/g;

/**
 * The words that opened a turn, on one line. A short paste counts as its words, and a
 * longer paste counts as its summary. An image has no words: its token and its caption go.
 */
export function promptLabel(request: string | undefined, attachments = 0): string {
  const parts = parseUserMessage(request ?? '');
  const words = parts
    .map((part) =>
      part.type === 'text'
        ? plainMarkdown(part.text.split(IMAGE_TOKEN).join(' ').slice(0, 4 * LABEL_MAX))
        : part.type === 'file' ? part.path
        : part.type === 'paste'
          ? part.content.length > SHORT_PASTE_MAX
            ? part.summary.replace(/^\[Pasted:[a-z]{12}:/, '[Pasted:')
            : part.content
          : '',
    )
    .join(' ')
    .replace(/\s+/g, ' ')
    .trim();
  if (words) return words.length > LABEL_MAX ? `${words.slice(0, LABEL_MAX - 1)}…` : words;
  const pictures = parts.some((part) => part.type === 'image') || IMAGE_TOKEN.test(request ?? '');
  return attachments > 0 || pictures ? 'Attachments only' : 'Empty message';
}

/**
 * The start of an answer as plain text on one line. Code blocks and dividers go, and
 * so do the marks of Markdown. The words of links, code spans and emphasis stay.
 */
export function answerExcerpt(markdown: string): string {
  const lines: string[] = [];
  let fence = '';
  for (const line of markdown.split('\n')) {
    const marker = FENCE_LINE.exec(line)?.[1];
    if (fence) {
      // Only a fence of the same character, at least as long, closes the block.
      if (marker && marker[0] === fence[0] && marker.length >= fence.length) fence = '';
    } else if (marker) {
      fence = marker;
    } else if (!DIVIDER_LINE.test(line)) {
      // The cells of a table row stay as words.
      const words = line.trimStart().startsWith('|') ? line.replace(/\|/g, ' ') : line;
      lines.push(words.replace(LINE_MARKS, ''));
    }
  }
  const text = lines
    .join(' ')
    .replace(ESCAPED, (_escape, mark: string) => String.fromCharCode(KEPT + mark.charCodeAt(0)))
    .replace(
      INLINE_MARKS,
      (_mark, _ticks, code?: string, label?: string, link?: string, stressed?: string) =>
        code ?? label ?? link ?? stressed ?? '',
    )
    .replace(KEPT_MARK, (kept) => String.fromCharCode(kept.charCodeAt(0) - KEPT))
    .replace(/\s+/g, ' ')
    .trim();
  return text.length > ANSWER_MAX ? `${text.slice(0, ANSWER_MAX - 1)}…` : text;
}

/** The answer of a turn as Markdown: its prose and its spoken text, in order. */
export function answerMarkdown(content: readonly ContentBlock[]): string {
  const parts: string[] = [];
  let length = 0;
  for (const block of content) {
    if (length >= ANSWER_SOURCE_MAX) break;
    const text = (
      block.type === 'prose' || block.type === 'visual'
        ? block.markdown
        : block.type === 'speech' || block.type === 'conversation'
          ? block.text
          : ''
    )?.trim();
    if (!text) continue;
    parts.push(text);
    length += text.length;
  }
  return parts.join('\n\n');
}

/**
 * Each status that the gateway gives a turn, as its outline state. The transcript sends the
 * durable `done`, `running`, `error` or `interrupted`. The fork points send the wire form:
 * `completed`, `streaming`, `failed` or `cancelled`. A turn that waits for a person is
 * `suspended`. An interrupted turn ended because the gateway stopped; nobody cancelled it.
 */
const STATUSES = new Map<string, OutlineStatus>([
  ['done', 'done'],
  ['completed', 'done'],
  ['running', 'running'],
  ['streaming', 'running'],
  ['queued', 'queued'],
  ['pending', 'queued'],
  ['suspended', 'waiting'],
  ['cancelled', 'cancelled'],
  ['interrupted', 'interrupted'],
  ['failed', 'failed'],
  ['error', 'failed'],
]);

/**
 * The outline state of a turn's wire `status`, or `null` for a status that the outline
 * does not name. As in the transcript, a settled turn whose loop ended in a cancel is
 * cancelled.
 */
export function outlineStatus(status?: string, priorOutcome?: string): OutlineStatus | null {
  const state = STATUSES.get(status ?? '') ?? null;
  return priorOutcome === 'cancelled' && state !== 'running' && state !== 'queued' ? 'cancelled' : state;
}

/** The notice of a turn that a fork copied while the turn still ran in the source. */
export function isForkNotice(block: ContentBlock): boolean {
  return block.type === 'notice' && block.code === 'turn_forked';
}

/** The notice of a subagent turn that its leader stopped. */
export function isLeaderCancelNotice(block: ContentBlock): boolean {
  return block.type === 'notice' && block.code === 'turn_cancelled_by_leader';
}

/**
 * The outline row of one turn. A transcript row gives its content, and a gateway fork
 * point gives the start of its answer. A turn that a fork settled has a cancelled status,
 * but nobody cancelled it. Its fork notice or `is_forked` makes the row forked.
 */
export function outlineEntry(turn: {
  turn_id: string;
  request?: string;
  display_request?: string;
  request_kind?: RequestKind;
  council?: TurnCouncil;
  attachments?: readonly unknown[];
  answer?: string;
  content?: readonly ContentBlock[];
  status?: string;
  prior_outcome?: string;
  is_forked?: boolean;
}): OutlineEntry {
  const answer = turn.content ? answerMarkdown(turn.content) : (turn.answer ?? '');
  const status = outlineStatus(turn.status, turn.prior_outcome);
  const forked = turn.is_forked || turn.content?.some(isForkNotice);
  const isCouncil = turn.request_kind === 'council';
  const note = isCouncil ? turn.council?.note : undefined;
  const request = (isCouncil ? councilRequestContent(turn.council) : undefined) ?? (turn.display_request || turn.request);
  return {
    id: turn.turn_id,
    label: note ?? promptLabel(request, turn.attachments?.length ?? 0),
    answer: answerExcerpt(answer.slice(0, ANSWER_SOURCE_MAX)),
    status: status === 'cancelled' && forked ? 'forked' : status,
    isCouncil,
    ...(note !== undefined ? { isCouncilNote: true } : {}),
  };
}

/** The turns and turn chunks that are direct children of `host`, in order. */
function rowsAndChunks(host: Element): HTMLElement[] {
  // Only the direct children are read. A `:scope >` query still visits each element of
  // each turn, and this runs in each frame of a scroll.
  return Array.from(host.children as HTMLCollectionOf<HTMLElement>).filter(
    (row) => row.dataset.turnId !== undefined || row.dataset.turnChunk !== undefined,
  );
}

/**
 * The turns of a transcript column, in order: its direct children with `data-turn-id`,
 * and those of each `data-turn-chunk` child.
 */
export function transcriptRows(column: Element | null): HTMLElement[] {
  if (!column) return [];
  return rowsAndChunks(column).flatMap((row) =>
    row.dataset.turnChunk !== undefined ? rowsAndChunks(row) : [row],
  );
}
