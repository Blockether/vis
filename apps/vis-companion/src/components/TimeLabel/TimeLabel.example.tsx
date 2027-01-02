import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { TimeLabel } from './TimeLabel';

export const group = 'Text';

export default function TimeLabelExample() {
  const [clock, setClock] = useState(true);
  const [divided, setDivided] = useState(false);
  const [transcript, setTranscript] = useState(false);
  return (
    <Example component="TimeLabel" summary="Show a duration with an optional clock and divider.">
      <Preview controls={<>
        <Checkbox checked={clock} onCheckedChange={setClock}>Clock</Checkbox>
        <Checkbox disabled={!clock} checked={divided} onCheckedChange={setDivided}>Divider</Checkbox>
        <Checkbox checked={transcript} onCheckedChange={setTranscript}>Transcript</Checkbox>
      </>}>
        <TimeLabel clock={clock} divided={divided} transcript={transcript}>1m 24s</TimeLabel>
      </Preview>
    </Example>
  );
}
