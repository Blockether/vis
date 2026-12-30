import { useRef, useState } from 'react';
import { Textarea } from '@/components/Textarea/Textarea';
import { Example } from '@/design/Example';
import { DraftActions } from './DraftActions';

export const group = 'Controls';

export default function DraftActionsExample() {
  const [draft, setDraft] = useState('Draft');
  const field = useRef<HTMLTextAreaElement>(null);
  return (
    <Example component="DraftActions" summary="Save or clear a draft.">
      <div className="w-full max-w-sm">
        <Textarea ref={field} aria-label="Draft" value={draft} onChange={event => setDraft(event.target.value)} />
        <DraftActions field={field} submitLabel="Save" disabled={!draft} onChange={setDraft} onBusy={() => {}}
          cancelLabel="Clear" onCancel={() => setDraft('')} onSave={() => setDraft(draft.trim())} />
      </div>
    </Example>
  );
}
