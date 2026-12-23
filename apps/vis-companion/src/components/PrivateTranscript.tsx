import type { Workspace } from '../lib/personal-workspace';
import type { TranscriptTurn } from '../lib/types';
import { StoredTurnRow } from './TranscriptRows';

export type History = Awaited<ReturnType<NonNullable<Workspace['open']>>>;

export function PrivateTranscript({ messages }: Pick<History, 'messages'>) {
  return <ol className="flex flex-col gap-(--layout-gap)">{messageRows(messages)}</ol>;
}

function messageRows(messages: History['messages']) {
  return messages.map(({ turn_id, question, answer }) => {
    const turn: TranscriptTurn = {
      turn_id,
      request: question,
      status: 'completed',
      steps: [],
      revisions: [],
      // Private history supplies text only. Never resolve embedded Markdown images.
      content: answer === null ? [] : [{ id: turn_id, type: 'conversation', phase: 'answer', text: answer }],
    };
    return <li key={turn_id}><StoredTurnRow turn={turn} requestOnly={answer === null} settled whole /></li>;
  });
}
