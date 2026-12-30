import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { VisualizationPrompt } from '@/lib/visualization-prompt';
import { BrowserComments, type BrowserComment } from './BrowserComments';

export const group = 'Browser';

const url = 'https://example.org/pricing';
const saved: BrowserComment[] = [
  { id: 'title', url, label: 'Page title', path: 'main > h1', comment: 'Use a shorter title.' },
  { id: 'start', url, label: 'Start button', path: 'main > section:nth-child(2) > button', comment: 'Make this button easier to see on a small screen.' },
];

function Panel({ notes: first, height }: { notes: BrowserComment[]; height: string }) {
  const [notes, setNotes] = useState(first);
  const [edit, setEdit] = useState<BrowserComment | null>(null);
  const [isOpen, setOpen] = useState(true);
  return (
    <div className={'flex w-full flex-col overflow-hidden border border-edge ' + height}>
      {isOpen && <BrowserComments key={edit ? 'edit' : 'list'} notes={notes} edit={edit} onEdit={setEdit} onChange={setNotes}
        onClose={() => { setEdit(null); setOpen(false); }} />}
      <div className="flex flex-1 items-center justify-center type-ui text-dialog-hint">
        {isOpen ? 'Page' : <Button variant="outline" onClick={() => setOpen(true)}>Show comments</Button>}
      </div>
    </div>
  );
}

export default function BrowserCommentsExample() {
  const [draft, setDraft] = useState('');
  return (
    <Example component="BrowserComments" summary="Notes on parts of a web page. Add them to the chat when they are ready.">
      <Row label="notes">
        <VisualizationPrompt.Provider value={(_text, label) => setDraft(label)}>
          <Panel notes={saved} height="h-136" />
        </VisualizationPrompt.Provider>
        <span role="status" className="type-ui text-dialog-hint">{draft ? 'Added to the chat: ' + draft : 'Nothing added yet'}</span>
      </Row>
      <Row label="empty, no chat"><Panel notes={[]} height="h-40" /></Row>
    </Example>
  );
}
