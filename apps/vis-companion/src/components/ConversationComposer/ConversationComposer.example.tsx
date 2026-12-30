import { useRef, useState } from 'react';
import { ComposerAttachmentPicker } from '@/components/ComposerAttachmentPicker/ComposerAttachmentPicker';
import { ComposerEditor } from '@/components/ComposerEditor/ComposerEditor';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';
import { Example, Row } from '@/design/Example';
import {
  ConversationComposerSend, ConversationComposerActions, ConversationComposerBody, ConversationComposer,
} from './ConversationComposer';

export const group = 'Composer';

function Composer({ label, note }: { label: string; note?: string }) {
  const editor = useRef<ComposerEditorElement>(null);
  const [text, setText] = useState('');
  const [status, setStatus] = useState('');
  function send(result: string) {
    if (editor.current) editor.current.value = '';
    setText('');
    setStatus(result);
  }
  return (
    <Row label={label}>
      <div className="w-full min-w-0">
        <ConversationComposer className="border border-field-edge">
          <ConversationComposerBody
            editor={<ComposerEditor editorRef={editor} disabled={false} aria-label={`Message, ${label}`}
              placeholder="Write a message" className="text-dialog-foreground" onEdit={(input) => setText(input.value)} />}
            actions={
              <ConversationComposerActions>
                <ComposerAttachmentPicker accept="image/*" disabled={false} isNative={false}
                  commands={{ addBrowserFiles: (files) => setStatus(`${files.length} attached`), pickNative: () => {} }} />
                <span role="status" className="min-w-0 flex-1 truncate type-ui text-dialog-hint">{status}</span>
                <ConversationComposerSend label="Send" title="Send. Hold to send now." disabled={!text.trim()}
                  onSend={() => send('Sent')} onHold={() => send('Sent now')} />
              </ConversationComposerActions>
            }>
            {note && <p role="alert" className="type-detail text-err-ink">{note}</p>}
          </ConversationComposerBody>
        </ConversationComposer>
      </div>
    </Row>
  );
}

export default function ConversationComposerExample() {
  const [sent, setSent] = useState(0);
  return (
    <Example component="ConversationComposer" summary="The card of the message field and its actions. Hold Send to send at once.">
      <Composer label="default" />
      <Composer label="with a note" note="Could not confirm session access." />
      <Row label="send button">
        <form className="flex items-center icon-row" onSubmit={(event) => { event.preventDefault(); setSent(sent + 1); }}>
          <ConversationComposerSend type="submit" label="Submit the form" />
          <ConversationComposerSend type="submit" label="Send is off" disabled />
          <span role="status" className="type-ui text-dialog-hint">Submitted: {sent}</span>
        </form>
      </Row>
    </Example>
  );
}
