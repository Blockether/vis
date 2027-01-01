import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { Example, Row } from '@/design/Example';
import { ConversationTranscript } from './ConversationTranscript';

export const group = 'Transcript';

const turns = [
  { id: 't1', request: 'Why is the session list slow?', answer: 'It reads the turns of each session on its own.' },
  { id: 't2', request: 'Can one query read them all?', answer: 'Yes. I changed the query and the list opens at once.' },
  { id: 't3', request: 'Add a test for it.', answer: 'The new test opens a list with 200 sessions.' },
] as const;
const frame = 'flex h-64 w-full min-w-0 flex-col overflow-hidden border border-edge';

const turnText = ({ request, answer }: typeof turns[number]) => (
  <>
    <Text as="p" variant="label" className="bg-code px-(--layout-md) py-(--layout-sm)">{request}</Text>
    <p className="px-(--layout-md) py-(--layout-md) type-answer text-white">{answer}</p>
  </>
);

export default function ConversationTranscriptExample() {
  const [shown, setShown] = useState(1);
  return (
    <Example component="ConversationTranscript" summary="The scroller and the reading column of a conversation.">
      <Row label="feed">
        <div className={frame}>
          <ConversationTranscript kind="feed" label="Turns of the example" column={null} busy={false} empty={false}
            before={shown < turns.length && (
              <div className="flex justify-center py-(--layout-sm)">
                <Button variant="outline" onClick={() => setShown(turns.length)}>Show earlier turns</Button>
              </div>
            )}>
            {turns.slice(-shown).map((turn) => <article key={turn.id} aria-label={turn.request}>{turnText(turn)}</article>)}
          </ConversationTranscript>
        </div>
      </Row>
      <Row label="list">
        <div className={frame}>
          <ConversationTranscript kind="list" column={null} busy={false} empty={false}>
            {turns.map((turn) => <li key={turn.id}>{turnText(turn)}</li>)}
          </ConversationTranscript>
        </div>
      </Row>
      <Row label="empty">
        <div className={frame}>
          <ConversationTranscript kind="feed" label="New conversation" column={null} busy={false} empty>
            <Text as="p" variant="description" className="m-auto">Ask something to start.</Text>
          </ConversationTranscript>
        </div>
      </Row>
    </Example>
  );
}
