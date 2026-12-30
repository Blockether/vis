import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Field, Row } from '@/design/Example';
import type { AppActionResult } from '@/lib/app-actions';
import { ActionStatus, DraftEditor } from './ReviewDraft';

export const group = 'Composer';

const states = ['saving', 'saved', 'offline', 'conflict', 'failed'] as const;

/** A click outside closes an editor, so a button opens it again. */
function Note({ id, first, onSave }: { id: string; first: string; onSave?: () => Promise<AppActionResult> }) {
  const [saved, setSaved] = useState(first);
  const [open, setOpen] = useState<'at first' | 'again' | null>('at first');
  if (!open) return (
    <div className="flex flex-wrap items-center gap-(--layout-md)">
      <Button onClick={() => setOpen('again')}>{saved ? 'Edit comment' : 'Add comment'}</Button>
      <span className="type-ui text-dialog-hint">{saved || 'No comment'}</span>
    </div>
  );
  return (
    <div className="border border-edge">
      <DraftEditor label="Comment on line 12" memoryId={`example:${id}`} saved={saved} maxLength={80} showFailureReason
        isFocusedOnOpen={open === 'again'} onClose={() => setOpen(null)}
        onSave={onSave ?? (async body => {
          setSaved(body);
          return { status: 'saved' };
        })} />
    </div>
  );
}

const refuse = async (): Promise<AppActionResult> => ({ status: 'failed', message: 'The gateway did not answer. Try again.' });

export default function ReviewDraftExample() {
  return (
    <Example component="ReviewDraft" summary="The editor of one comment, and the word that tells if it was saved.">
      <Field label="new"><Note id="new" first="" /></Field>
      <Field label="saved text"><Note id="saved" first="Use the shared helper here." /></Field>
      <Field label="save fails"><Note id="fails" first="Rename this file." onSave={refuse} /></Field>
      <Row label="ActionStatus">{states.map(status => <ActionStatus key={status} status={status} />)}</Row>
    </Example>
  );
}
