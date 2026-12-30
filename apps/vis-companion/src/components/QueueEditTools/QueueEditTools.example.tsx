import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { QueueEditTools } from './QueueEditTools';

export const group = 'Composer';

const client = { transcribeVoice: async () => ({ text: 'Also check the phone.' }) };

export default function QueueEditToolsExample() {
  const [status, setStatus] = useState('Nothing added');
  return (
    <Example component="QueueEditTools" summary="Adds files or dictated words to a message that waits in the queue.">
      <Row compact label="default">
        <QueueEditTools client={client} sid="example" onText={setStatus} onError={setStatus}
          onBusy={(busy) => { if (busy) setStatus('Recording…'); }}
          onFiles={(files) => setStatus(files.map((file) => file.name).join(', '))} />
        <span role="status" className="min-w-0 wrap-anywhere type-ui text-dialog-hint">{status}</span>
      </Row>
    </Example>
  );
}
