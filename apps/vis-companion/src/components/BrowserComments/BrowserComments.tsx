import { useContext, useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { DraftSubmit } from '@/components/DraftActions/DraftActions';
import { TrashIcon, VisibilityIcon } from '@/components/Icons/Icons';
import { Input } from '@/components/Input/Input';
import type { Selection } from '@/lib/browser-annotations';
import { isSubmitEnter } from '@/lib/keyboard';
import { hasHardwarePointer } from '@/lib/pointer';
import { inlineChip } from '@/lib/ui/inline-chip-variants';
import { VisualizationPrompt } from '@/lib/visualization-prompt';
import { describe, saveNote } from './feedback';

export type BrowserComment = Selection & { id: string; url: string; comment: string };

type Props = {
  notes: BrowserComment[];
  edit: BrowserComment | null;
  onEdit: (note: BrowserComment | null) => void;
  onChange: (notes: BrowserComment[]) => void;
  onClose: () => void;
  floating?: boolean;
  expanded?: boolean;
  onReview: () => void;
  markersHidden?: boolean;
  onToggleMarkers: () => void;
};

export function BrowserComments({ notes, edit, onEdit, onChange, onClose, expanded, floating, onReview, markersHidden, onToggleMarkers }: Props) {
  const prepare = useContext(VisualizationPrompt);
  const field = useRef<HTMLTextAreaElement>(null);
  const [busy, setBusy] = useState(false);
  const disabled = busy || !edit?.comment.trim() || edit.comment.length > 2000;
  const change = (comment: string) => { if (edit) onEdit({ ...edit, comment }); };
  const cancel = () => onEdit(null);
  function commit() {
    if (!edit || disabled) return;
    onChange(saveNote(notes, edit));
    cancel();
  }
  const tag = edit && /^[a-z][a-z0-9-]*(?=[:#.]|$)/i.exec(edit.path.split(' > ').at(-1) ?? '')?.[0];
  const visibility = markersHidden ? 'Show markers' : 'Hide markers';
  const review = 'Review ' + notes.length + (notes.length === 1 ? ' annotation' : ' annotations');
  return (
    <div className={`flex min-h-0 flex-col gap-(--layout-xs) overflow-auto border-edge bg-panel edge-start edge-end py-(--layout-xs) type-ui ${floating ? 'max-h-full min-w-0 flex-1 border-l' : 'max-h-1/2 shrink-0 border-t'}`}>
      {edit ? (
        <form className="flex flex-col gap-(--layout-xs)" onSubmit={event => { event.preventDefault(); commit(); }}
          onKeyDown={event => {
            if (event.key === 'Escape') {
              event.preventDefault();
              event.stopPropagation();
              cancel();
            } else if (event.target === field.current && isSubmitEnter(event.nativeEvent)) {
              event.preventDefault();
              commit();
            }
          }}>
          <div className="flex min-h-(--layout-touch-target) items-center gap-(--layout-xs) icon-row">
            <span className={inlineChip()} title={edit.path}>{tag ? '<' + tag + '>' : edit.label}</span>
            <span className="min-w-0 flex-1 truncate text-dialog-hint" title={edit.path}>
              {edit.path.startsWith('viewport(') ? 'HTML unavailable' : edit.label === tag ? edit.path : edit.label}
            </span>
            {notes.some(note => note.id === edit.id) &&
              <Button size="icon" variant="ghost" aria-label="Delete comment" onClick={() => {
                onChange(notes.filter(note => note.id !== edit.id));
                cancel();
              }}><TrashIcon /></Button>}
            <Button variant="close" aria-label="Cancel comment" onClick={cancel} />
          </div>
          <div className="draft-frame draft-row flex flex-wrap items-center icon-row px-(--layout-field-inset) text-muted [&>p]:basis-full">
            <Input ref={field} multiline autoGrow autoFocus={hasHardwarePointer()} aria-label="Comment"
              className="min-h-0 flex-1 border-0 bg-transparent px-0" placeholder="Add a comment…"
              value={edit.comment} maxLength={2000} onChange={event => change(event.target.value)} />
            <DraftSubmit field={field} onChange={change} onBusy={setBusy} submitLabel="Save comment" disabled={disabled} />
          </div>
        </form>
      ) : (
        <>
          <div className="flex min-h-(--layout-touch-target) items-center icon-row">
            <Button size="inline" variant="ghost" className="min-w-0 flex-1 justify-start gap-(--layout-sm) truncate px-0 type-ui"
              aria-label={review} aria-expanded={!!expanded} disabled={!notes.length} onClick={onReview}>
              <span className="truncate">Annotating</span><span className="figures-table text-accent-ink">{notes.length}</span>
            </Button>
            {notes.length > 0 && <>
              <Button size="icon" variant="ghost" aria-label={visibility} title={visibility} onClick={onToggleMarkers}>
                <VisibilityIcon shown={!!markersHidden} />
              </Button>
              <Button size="icon" variant="ghost" aria-label="Clear all" title="Clear all" onClick={() => onChange([])}><TrashIcon /></Button>
              {prepare && <Button size="sm" onClick={() => {
                for (const note of notes) prepare(describe(note), note.label, 'Browser');
                onClose();
              }}>Add to chat</Button>}
            </>}
            <Button variant="close" aria-label="Stop annotating" onClick={onClose} />
          </div>
          {expanded && notes.map((note, index) => (
            <Button key={note.id} size="inline" variant="ghost" className="min-h-(--layout-touch-target) shrink-0 justify-start px-0 type-ui"
              onClick={() => onEdit(note)}>
              <span className="truncate">{index + 1}. {note.label} · {note.comment}</span>
            </Button>
          ))}
        </>
      )}
    </div>
  );
}
