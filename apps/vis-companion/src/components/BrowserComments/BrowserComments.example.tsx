import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { BrowserComments, type BrowserComment } from './BrowserComments';

export const group = 'Browser';

const button: BrowserComment = {
  id: 'start', url: 'https://example.org/pricing', label: 'Start', path: 'main > section > button',
  target: 'button.primary', parent: true, comment: '',
};
const area: BrowserComment = {
  id: 'area', url: button.url, label: 'Area', path: 'viewport(x=24, y=12, width=220, height=32)', comment: 'Align the buttons.',
};

export default function BrowserCommentsExample() {
  const [notes, setNotes] = useState([area]);
  const [edit, setEdit] = useState<BrowserComment | null>(button);
  const [preview, show] = useState(false);
  return (
    <Example component="BrowserComments" summary="Add a comment to an element or an area. The editor follows the selection.">
      <Row label="page">
        <div className="relative flex h-48 w-full flex-col items-center border border-edge">
          <div className={`flex gap-(--layout-sm) p-(--layout-md) ${preview ? 'bg-accent-surface' : ''}`}>
            {[button, area].map(target => <Button key={target.id} variant="outline"
              onClick={() => setEdit(notes.find(note => note.id === target.id) ?? { ...target, comment: '' })}>
              {target.label}
            </Button>)}
          </div>
          <BrowserComments floating notes={notes} edit={edit} onEdit={setEdit} onChange={setNotes} onParent={action => {
            show(action === 'preview');
            if (action === 'select' && edit) setEdit({ ...edit, target: 'section', path: 'main > section', parent: false });
          }} />
        </div>
      </Row>
    </Example>
  );
}
