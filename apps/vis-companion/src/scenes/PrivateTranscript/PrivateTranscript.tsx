import type { HeldTurn } from '@/lib/types';
import { StoredTurnRow } from '@/scenes/TranscriptRows/TranscriptRows';

export type History = {
  title: string | null;
  messages: { turn_id: string; question: string; answer: string | null }[];
};

export function PrivateTranscript({ messages }: Pick<History, 'messages'>) {
  return <ol className="flex flex-col gap-(--layout-gap)">{messageRows(messages)}</ol>;
}

function messageRows(messages: History['messages']) {
  return messages.map(({ turn_id, question, answer }) => {
    const turn: HeldTurn = {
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
