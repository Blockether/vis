import { memo, type ComponentProps, type ReactNode } from 'react';
import { AssistantMessage, TranscriptChunk, UserMessage } from './ChatContent';
import { TurnDisclosureScope } from '../lib/chunk-hold';
import { turnChunks } from '../lib/turn-chunks';
import type { TranscriptTurn } from '../lib/types';

/**
 * The scroller of a transcript. The session screen and the HTML export share it, so an exported
 * transcript lays out at the same width, with the same container queries, as the screen.
 *
 * iOS WebKit reads `overscroll-behavior: contain` as no rubber band at all: measured on an
 * iOS 18.6 simulator, the transcript stopped dead at its ends. Only iOS supports
 * `-webkit-touch-callout`, so iOS gets its own bounce back and other hosts keep `contain`.
 */
export const TRANSCRIPT_SCROLLER_CLASS =
  '@container/transcript min-h-0 flex-1 overflow-x-hidden overflow-y-auto overscroll-contain supports-[-webkit-touch-callout:none]:overscroll-y-auto scroll-pb-8 [overflow-anchor:none]';

/**
 * The reading column inside the scroller. `outline` keeps the gutter of the outline rail
 * beside the text, and `empty` centres the new-session cue instead of the turns.
 */
export function transcriptColumnClass({ outline, empty }: { outline: boolean; empty: boolean }): string {
  return `transcript-column mx-auto min-h-full w-full max-w-3xl mouse:max-w-6xl ${outline ? 'has-outline' : ''} ${
    empty ? 'flex flex-col py-4 sm:py-6' : 'flex flex-col justify-end pb-10'
  }`;
}

/** The transcript shows its outline rail, and keeps the rail's gutter, from two turns. */
export const OUTLINE_MIN_TURNS = 2;

/**
 * The layer of the outline rail over the transcript. The rail stands in the gutter that
 * `has-outline` keeps beside the text, centred on the transcript, and never in the unsafe edge
 * of a notched phone. A narrow screen has no gutter: the rail stands over the text, hidden.
 */
export const OUTLINE_RAIL_CLASS =
  'pointer-events-none absolute inset-0 z-10 mx-auto flex max-w-3xl items-center justify-end pr-[env(safe-area-inset-right)] mouse:max-w-6xl';

/**
 * One persisted turn of a transcript: the request, then the answer. The HTML export draws the same row.
 */
export function StoredTurnRow({
  turn,
  feedPosition,
  feedSize,
  ...answer
}: Omit<ComponentProps<typeof AssistantMessage>, 'turn'> & {
  turn: TranscriptTurn;
  feedPosition?: number;
  feedSize?: number;
}) {
  const request = turn.display_request || turn.request || '';
  // A turn skips its own paint, in `AssistantMessage` (`useMeasuredPaintSkip`), never from
  // this wrapper: the size a skip stands in for has to be the one that turn MEASURED.
  const Row = feedPosition === undefined ? 'div' : 'article';
  return (
    <TurnDisclosureScope value={turn.turn_id}>
      <Row
        data-turn-id={turn.turn_id}
        tabIndex={feedPosition === undefined ? undefined : -1}
        aria-posinset={feedPosition}
        aria-setsize={feedSize}
      >
        {/* A Council message has no row of its own: the reply names its sender, a chip that opens it. */}
        {turn.request_kind !== 'council' && (request || (turn.attachments?.length ?? 0) > 0) && (
          <UserMessage
            position={turn.position}
            createdAt={turn.created_at}
            requestKind={turn.request_kind}
            council={turn.council}
            attachments={turn.attachments}
            client={answer.client}
            sid={answer.sid}
            turnId={turn.turn_id}
          >
            {request}
          </UserMessage>
        )}
        <AssistantMessage turn={turn} {...answer} />
      </Row>
    </TurnDisclosureScope>
  );
}

/**
 * The stored turn rows in chunks of the column. `rows` stands in the order of `turns`.
 * The newest chunk is where the reader and the stream are: it is never skipped.
 */
export const TurnChunks = memo(function TurnChunks({
  turns,
  rows,
  pinnedTurnId,
}: {
  turns: readonly { position?: number; turn_id: string }[];
  rows: readonly ReactNode[];
  /** The turn a jump is going to: its chunk mounts whatever the band says. */
  pinnedTurnId?: string | null;
}) {
  const chunks = turnChunks(turns);
  const landing = pinnedTurnId == null ? -1 : chunks.findIndex((chunk) =>
    chunk.turns.some((turn) => turn.turn_id === pinnedTurnId));
  return chunks.map((chunk, at) => {
    const live = at === chunks.length - 1;
    // The short native glide can start in a neighbor. Mount both sides in the
    // same commit as the target so the glide never aims from a guessed height.
    const pinned = landing >= 0 && Math.abs(landing - at) <= 1;
    return (
      <TranscriptChunk
        key={chunk.key}
        live={live}
        pinned={pinned}
        // Older chunks start empty and mount when they come near the reader, so a jump or
        // a page of history does not mount every turn between the reader and the tail.
        deferred={at > 0}
        turnIds={chunk.turns.map((turn) => turn.turn_id)}
      >
        {rows.slice(chunk.start, chunk.start + chunk.turns.length)}
      </TranscriptChunk>
    );
  });
});
