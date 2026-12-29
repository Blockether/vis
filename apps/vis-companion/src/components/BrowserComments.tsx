import { useContext, useState } from 'react';
import { VisualizationPrompt } from '../lib/visualization-prompt';
import type { Selection } from './DesktopPage';
import { TrashIcon } from './icons';
import { Button, CloseButton } from './ui/button';
import { Textarea } from './ui/textarea';

export type BrowserComment = Selection & { id: string; url: string; comment: string };

// Send only reviewed notes. Keep query strings, fragments and page HTML out of the draft.
function describe(notes: BrowserComment[]) {
  const quote = (text: string) => JSON.stringify(text.replace(/[\u200b-\u200f\u2028-\u202e\u2066-\u2069]/g, ''));
  return ['Browser feedback', ...notes.map(({ url, label, path, comment }) => {
    const page = new URL(url);
    return '- ' + quote(page.origin + page.pathname) + ' ' + quote(label) + ' ' + quote(path) + '\n  Comment: ' + quote(comment);
  })].join('\n');
}

type Props = {
  notes: BrowserComment[];
  edit: BrowserComment | null;
  onEdit: (note: BrowserComment | null) => void;
  onChange: (notes: BrowserComment[]) => void;
  onClose: () => void;
};

export function BrowserComments({ notes, edit, onEdit, onChange, onClose }: Props) {
  const prepare = useContext(VisualizationPrompt);
  const [text, setText] = useState(edit?.comment ?? '');
  const save = () => {
    if (!edit || !text.trim()) return;
    const updated = { ...edit, comment: text.trim() };
    onChange(notes.includes(edit) ? notes.map(note => note === edit ? updated : note) : [...notes, updated]);
    onEdit(null);
  };
  return (
    <div className="flex max-h-1/2 shrink-0 flex-col gap-(--layout-sm) overflow-auto border-b border-edge edge-start edge-end py-(--layout-md) type-control-detail">
      <div className="flex items-center justify-between gap-(--layout-md)">
        <span className="truncate emphasis-heading">{edit?.label ?? 'Comments'}</span>
        <CloseButton aria-label="Close comments" onClick={onClose} />
      </div>
      {edit ? (
        <>
          <span className="truncate face-code text-dialog-hint" title={edit.path}>{edit.path}</span>
          <Textarea autoGrow autoFocus aria-label="Comment" placeholder="Describe the change…" value={text} maxLength={2000}
            onChange={(event) => setText(event.target.value)} onKeyDown={(event) => {
              if (event.key === 'Escape') { event.stopPropagation(); onClose(); }
              if (event.key === 'Enter' && (event.metaKey || event.ctrlKey)) save();
            }} />
          <Button size="sm" className="self-end" disabled={!text.trim()} onClick={save}>Save comment</Button>
        </>
      ) : (
        <>
          {!notes.length && <span className="text-dialog-hint">Use Annotate to leave a comment on the page.</span>}
          {notes.map((note, index) => (
            <div key={note.id} className="flex items-center gap-(--layout-icon-gap)">
              <Button size="inline" variant="ghost" className="min-w-0 flex-1 justify-start" onClick={() => onEdit(note)}>
                <span className="truncate">{index + 1}. {note.label} · {note.comment}</span>
              </Button>
              <Button size="icon" variant="ghost" aria-label="Delete comment" onClick={() => onChange(notes.filter(item => item !== note))}>
                <TrashIcon />
              </Button>
            </div>
          ))}
          {notes.length > 0 && prepare && (
            <Button size="sm" className="self-end" onClick={() => {
              prepare(describe(notes), notes.map(note => note.label).join(', '));
              onClose();
            }}>Add to chat</Button>
          )}
        </>
      )}
    </div>
  );
}
