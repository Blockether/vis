import { useContext, useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { DraftSubmit } from '@/components/DraftActions/DraftActions';
import { CheckIcon, DropdownChevronIcon, TrashIcon, VisibilityIcon } from '@/components/Icons/Icons';
import { Input } from '@/components/Input/Input';
import { Separator } from '@/components/Separator/Separator';
import type { Selection } from '@/lib/browser-annotations';
import { isSubmitEnter } from '@/lib/keyboard';
import { hasHardwarePointer } from '@/lib/pointer';
import { inlineChip } from '@/lib/ui/inline-chip-variants';
import { VisualizationPrompt } from '@/lib/visualization-prompt';
import { AnnotationDock } from './AnnotationDock';
import { describe, saveNote } from './feedback';

export type BrowserComment = Selection & { id: string; url: string; comment: string };

type Props = {
  notes: BrowserComment[];
  edit: BrowserComment | null;
  onEdit: (note: BrowserComment | null) => void;
  onChange: (notes: BrowserComment[]) => void;
  onClose: () => void;
  floating?: boolean;
  scale?: number;
  expanded?: boolean;
  onReview: () => void;
  markersHidden?: boolean;
  onToggleMarkers: () => void;
};

function isArea(note: BrowserComment) {
  return note.path.startsWith('viewport(');
}

export function BrowserComments({ notes, edit, onEdit, onChange, onClose, expanded, floating, scale, onReview, markersHidden, onToggleMarkers }: Props) {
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
  const index = notes.findIndex(note => note.id === edit?.id);
  const number = (index < 0 ? notes.length : index) + 1;
  const tag = edit && /^[a-z][a-z0-9-]*(?=[:#.]|$)/i.exec(edit.path.split(' > ').at(-1) ?? '')?.[0];
  const visibility = markersHidden ? 'Show markers' : 'Hide markers';
  const pending = edit && !disabled ? saveNote(notes, edit) : notes;
  const review = 'Review ' + pending.length + (pending.length === 1 ? ' annotation' : ' annotations');
  const editor = edit && (
    <div className={`min-h-0 overflow-auto border-edge bg-panel edge-start edge-end py-(--layout-xs) type-ui ${floating ? 'min-w-0 flex-1 border-l' : 'max-h-1/2 shrink-0 border-t'}`}>
      <form key={edit.id} className="flex flex-col gap-(--layout-xs)" onSubmit={event => { event.preventDefault(); commit(); }}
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
          {isArea(edit) ? <span className={inlineChip()}>{number}</span> :
            <span className={inlineChip()} title={edit.path}>{tag ? '<' + tag + '>' : edit.label}</span>}
          <span className="min-w-0 flex-1 truncate text-dialog-hint" title={isArea(edit) ? undefined : edit.path}>
            {!isArea(edit) && (edit.label === tag ? edit.path : edit.label)}
          </span>
          {index >= 0 &&
            <Button size="icon" variant="ghost" aria-label="Delete comment" onClick={() => {
              onChange(notes.filter(note => note.id !== edit.id));
              cancel();
            }}><TrashIcon /></Button>}
          <Button variant="close" aria-label="Cancel comment" onClick={cancel} />
        </div>
        <div className="draft-frame min-h-7 flex flex-wrap items-center icon-row px-(--layout-field-inset) text-muted [&>p]:basis-full">
          <Input ref={field} multiline rows={1} autoFocus={hasHardwarePointer()} aria-label="Comment"
            className="h-lh min-h-0 flex-1 resize-none overflow-y-auto overscroll-contain border-0 bg-transparent p-0" placeholder="Add a comment…"
            value={edit.comment} maxLength={2000} onChange={event => change(event.target.value)} />
          <DraftSubmit field={field} onChange={change} onBusy={setBusy} submitLabel="Save comment" disabled={disabled} />
        </div>
      </form>
    </div>
  );
  const bar = (
    <div className={`flex min-h-0 flex-col border-edge bg-panel type-ui ${floating ? 'min-w-0 flex-1 border-l' : 'max-h-1/2 shrink-0 border-t'}`}>
      {expanded && !edit && notes.length > 0 && (
        <div className="flex min-h-0 flex-col overflow-auto border-b border-edge edge-start edge-end">
          {notes.map((note, index) => (
            <Button key={note.id} size="inline" variant="ghost" className="min-h-(--layout-touch-target) min-w-0 shrink-0 self-stretch px-0 type-ui"
              onClick={() => onEdit(note)}>
              <span className="w-full truncate text-left">{index + 1}. {!isArea(note) && note.label + ' · '}{note.comment}</span>
            </Button>
          ))}
          <Button size="inline" variant="ghost" className="min-h-(--layout-touch-target) shrink-0 self-stretch justify-start gap-(--layout-sm) px-0 text-muted type-ui"
            onClick={() => {
              onChange([]);
              if (markersHidden) onToggleMarkers();
              onReview();
            }}><TrashIcon />Clear all</Button>
        </div>
      )}
      <div role="group" aria-label="Annotations" className="flex h-(--height-md) shrink-0 items-center icon-row pe-(--layout-sm)">
        <Button size="inline" variant="ghost" className="min-w-0 flex-1 justify-start gap-(--layout-sm) ps-(--layout-xs) truncate type-ui"
          aria-label={review} aria-expanded={!!expanded} disabled={!notes.length || !!edit} onClick={onReview}>
          <span className="truncate">Annotating</span>
          {pending.length > 0 && <span className="figures-table text-accent-ink">{pending.length}</span>}
          {!!notes.length && !edit && <DropdownChevronIcon className={expanded ? '' : 'rotate-180'} />}
        </Button>
        {notes.length > 0 && <Button size="icon" variant="ghost" aria-label={visibility} title={visibility}
          onClick={onToggleMarkers}><VisibilityIcon shown={!!markersHidden} /></Button>}
        {prepare && pending.length > 0 && <>
          <Button size="icon" variant="ghost" aria-label="Accept" title="Accept"
            className="enabled:text-accent-ink" disabled={busy} onClick={() => {
              pending.forEach((note, i) => prepare(describe(note), isArea(note) ? String(i + 1) : note.label, 'Browser'));
              onChange([]);
              onClose();
            }}><CheckIcon /></Button>
          <Separator decorative className="mx-(--layout-xs)" />
        </>}
        <Button variant="close" aria-label="Stop annotating" title="Stop annotating" onClick={onClose} />
      </div>
    </div>
  );
  if (!floating) return <>{editor}{bar}</>;
  return (
    <>
      {edit && <AnnotationDock key={edit.id} target={edit.rect ?? null} scale={scale}>{editor}</AnnotationDock>}
      <AnnotationDock>{bar}</AnnotationDock>
    </>
  );
}
