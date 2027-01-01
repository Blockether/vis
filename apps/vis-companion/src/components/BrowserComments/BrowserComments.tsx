import { useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { DraftSubmit } from '@/components/DraftActions/DraftActions';
import { CheckIcon, CloseIcon, MoveUpIcon, TrashIcon } from '@/components/Icons/Icons';
import { Input } from '@/components/Input/Input';
import type { ParentAction, Selection } from '@/lib/browser-annotations';
import { isSubmitEnter } from '@/lib/keyboard';
import { hasHardwarePointer } from '@/lib/pointer';
import { inlineChip } from '@/lib/ui/inline-chip-variants';
import { AnnotationDock } from './AnnotationDock';
import { saveNote } from './feedback';

export type BrowserComment = Selection & { id: string; url: string; comment: string; number?: number };

type Props = {
  notes: BrowserComment[];
  edit: BrowserComment | null;
  onEdit: (note: BrowserComment | null) => void;
  onChange: (notes: BrowserComment[]) => void;
  floating?: boolean;
  anchor?: Selection['rect'] | null;
  scale?: number;
  onParent?: (action: ParentAction | undefined) => void;
};

export function BrowserComments({ notes, edit, onEdit, onChange, floating, anchor, scale, onParent }: Props) {
  const field = useRef<HTMLTextAreaElement>(null);
  const preview = useRef(false);
  const [busy, setBusy] = useState(false);
  if (!edit) return null;
  const disabled = busy || !edit.comment.trim() || edit.comment.length > 2000;
  const change = (comment: string) => onEdit({ ...edit, comment });
  const cancel = () => onEdit(null);
  const commit = () => {
    if (disabled) return;
    onChange(saveNote(notes, edit));
    cancel();
  };
  const index = notes.findIndex(note => note.id === edit.id);
  const area = edit.path.startsWith('viewport(');
  const number = edit.number ?? (index < 0 ? notes.length : index) + 1;
  const tag = /^[a-z][a-z0-9-]*(?=[:#.]|$)/i.exec(edit.path.split(' > ').at(-1) ?? '')?.[0];
  const editor = (
    <div className={`min-h-0 overflow-auto border-edge bg-panel px-(--layout-sm) py-(--layout-xs) type-ui ${floating ? 'min-w-0 flex-1' : 'max-h-1/2 shrink-0 border-t'}`}>
      <form key={edit.id} className="flex flex-col" onSubmit={event => { event.preventDefault(); commit(); }}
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
        <div className="flex h-(--height-sm) items-center icon-row row-reach">
          <div className="flex min-w-0 max-w-[16ch] items-center">
            <span className={inlineChip({ split: true })}>
              <span className="truncate px-(--layout-xs)" title={area ? undefined : edit.path}>{area ? number : edit.target || tag || edit.label}</span>
            </span>
          </div>
          {!area && edit.parent && onParent &&
            <Button nativeClick size="icon" variant="plain" aria-label="Select parent element" title="Select parent element"
              onPointerEnter={event => {
                if (event.pointerType === 'touch') return;
                preview.current = true;
                onParent('preview');
              }}
              onPointerLeave={() => {
                if (preview.current) onParent(undefined);
                preview.current = false;
              }}
              onClick={() => {
                preview.current = false;
                onParent('select');
              }}><MoveUpIcon className="size-(--icon-row)" /></Button>}
          <span className="flex-1" />
          {index >= 0 &&
            <Button size="icon" variant="plain" aria-label="Delete comment" onClick={() => {
              onChange(notes.filter(note => note.id !== edit.id));
              cancel();
            }}><TrashIcon /></Button>}
        </div>
        <div className="draft-frame min-h-7 flex flex-wrap items-center icon-row px-(--layout-field-inset) text-muted [&>p]:basis-full">
          <Input ref={field} multiline rows={1} autoFocus={hasHardwarePointer()} aria-label="Comment"
            className="h-lh min-h-0 flex-1 resize-none overflow-y-auto overscroll-contain border-0 bg-transparent p-0" placeholder="Add comment…"
            value={edit.comment} maxLength={2000} onChange={event => change(event.target.value)} />
          <DraftSubmit field={field} onChange={change} onBusy={setBusy} disabled={disabled}
            submitLabel={index < 0 ? 'Add comment' : 'Save comment'} submitIcon={edit.comment.trim() ? <CheckIcon /> : null} />
          <Button type="button" size="icon" variant="plain" aria-label="Cancel comment" title="Cancel comment" onClick={cancel}>
            <CloseIcon className="size-(--icon-row)" />
          </Button>
        </div>
      </form>
    </div>
  );
  return floating ? <AnnotationDock key={edit.id} target={anchor === undefined ? edit.rect : anchor} scale={scale}>{editor}</AnnotationDock> : editor;
}
