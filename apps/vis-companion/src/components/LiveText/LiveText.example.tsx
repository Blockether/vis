import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { LiveText } from './LiveText';

export const group = 'Text';

const sentences = [
  'The list reads the turns of each session on its own.',
  'One query can read them all.',
  'I change the query and keep the order of the rows.',
  'All tests pass.',
];
const captions = ['Reading the session list', 'Running the tests', 'Writing the answer'];

export default function LiveTextExample() {
  const [count, setCount] = useState(1);
  const [caption, setCaption] = useState(0);
  const isDone = count === sentences.length;
  return (
    <Example component="LiveText" summary="Text that is written in letter by letter while it arrives.">
      <Row label="grows">
        <LiveText live className="w-full type-answer text-white">{sentences.slice(0, count).join(' ')}</LiveText>
        <Button variant="outline" onClick={() => setCount(isDone ? 1 : count + 1)}>{isDone ? 'Start again' : 'Next sentence'}</Button>
      </Row>
      <Row label="changes">
        <LiveText as="span" live rewrites className="w-full type-ui text-vis-message">{captions[caption]}</LiveText>
        <Button variant="outline" onClick={() => setCaption((caption + 1) % captions.length)}>Next step</Button>
      </Row>
      <Row label="complete"><LiveText live={false} className="type-answer text-white">This text is here at once.</LiveText></Row>
    </Example>
  );
}
