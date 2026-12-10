import { Capacitor } from '@capacitor/core';
import type { ComponentProps } from 'react';
import { AssistantMessage, MeasuredHistoryRow, UserMessage } from './ChatContent';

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

type StoredTurnProps = ComponentProps<typeof AssistantMessage>;

/** Park finished prose only, not stateful traces, media or live content. */
function isParkableTurn({ turn, whole, isForking, team }: StoredTurnProps): boolean {
  const step = turn.iterations?.length === 1 ? turn.iterations[0] : null;
  return !!step?.assistant_prose && turn.status === 'completed' && !whole && !isForking && !team &&
    !turn.attachments?.length && !turn.content?.length && !turn.iterations_offset &&
    !step.forms?.length && !step.attachments?.length && !step.user_input?.length;
}

/** A persisted request and answer. The HTML export draws the same row. */
export function StoredTurnRow({ measuredHistory, ...row }: StoredTurnProps) {
  const { turn } = row;
  if (measuredHistory && isParkableTurn(row)) {
    const findable = typeof document !== 'undefined' && !!document.body && 'onbeforematch' in document.body;
    // Native mobile has no browser find UI. Web browsers without beforematch
    // must keep the original subtree so their own Find can still see it.
    if (findable || Capacitor.isNativePlatform()) {
      return (
        <MeasuredHistoryRow turn={turn} findable={findable}>
          {storedTurnBody({ ...row, measuredHistory: true })}
        </MeasuredHistoryRow>
      );
    }
  }
  return <div data-turn-id={turn.turn_id}>{storedTurnBody(row)}</div>;
}

function storedTurnBody({ turn, ...answer }: StoredTurnProps) {
  const request = turn.display_request || turn.request || '';
  // A turn skips its own paint, in `AssistantMessage` (`useMeasuredPaintSkip`), never from
  // this wrapper: the size a skip stands in for has to be the one that turn MEASURED.
  return (
    <>
      {(turn.request_kind === 'council' || request || (turn.attachments?.length ?? 0) > 0) && (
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
    </>
  );
}
