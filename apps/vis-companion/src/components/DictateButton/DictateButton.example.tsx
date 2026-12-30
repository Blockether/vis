import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { DictateButton } from './DictateButton';

export const group = 'Controls';

const client = { transcribeVoice: async () => ({ text: 'Transcribed words' }) };

export default function DictateButtonExample() {
  const [status, setStatus] = useState('');
  return (
    <Example component="DictateButton" summary="Records a voice note and returns its text.">
      <Row compact label="default">
        <DictateButton sid="example" client={client} onText={setStatus} onBusy={() => {}} onError={message => setStatus(message ?? '')} />
        <span role="status" className="type-ui text-dialog-hint">{status}</span>
      </Row>
      <Row compact label="disabled"><DictateButton disabled sid="example" client={client} onText={setStatus} onBusy={() => {}} onError={() => {}} /></Row>
    </Example>
  );
}
