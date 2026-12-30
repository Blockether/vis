import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { createComposerPaste, designAnnotation } from '@/lib/paste';
import { PasteEditor } from './PasteEditor';

export const group = 'Composer';

const steps = 'Steps to reproduce:\n1. Open a long session.\n2. Scroll to the first turn.\n3. Rename the session.\n\nExpected: the list keeps its place.';
const pastes = [
  { label: 'Edit pasted text', paste: createComposerPaste(1, steps) },
  { label: 'Edit design comment', paste: designAnnotation(2, 'Make this button smaller.', 'Header button') },
];

export default function PasteEditorExample() {
  const [index, setIndex] = useState<number>();
  const [saved, setSaved] = useState(() => pastes.map(({ paste }) => paste.content));
  const close = () => setIndex(undefined);
  return (
    <Example component="PasteEditor" summary="Edits a long paste that the message shows as one chip.">
      {pastes.map(({ label }, at) => (
        <Button key={label} aria-haspopup="dialog" onClick={() => setIndex(at)}>{label}</Button>
      ))}
      <p role="status" className="type-ui text-dialog-hint">Saved text: {saved[0].length} characters</p>
      {index !== undefined && (
        <div className="relative h-96 w-full overflow-hidden border border-edge">
          <PasteEditor key={index} paste={{ ...pastes[index].paste, content: saved[index] }} onDismiss={close}
            onSave={(content) => { setSaved(saved.map((text, at) => at === index ? content : text)); close(); }} />
        </div>
      )}
    </Example>
  );
}
