import { useState } from 'react';
import { Button } from '@/components/Button';
import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import type { AppActionResult } from '@/lib/app-actions';
import { DraftEditor } from './DraftEditor';

export const group = 'Composer';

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
    <DraftEditor label="Comment on line 12" memoryId={`example:${id}`} saved={saved} maxLength={80} showFailureReason
      isFocusedOnOpen={open === 'again'} onClose={() => setOpen(null)}
      onSave={onSave ?? (async body => {
        setSaved(body);
        return { status: 'saved' };
      })} />
  );
}

const refuse = async (): Promise<AppActionResult> => ({ status: 'failed', message: 'The gateway did not answer. Try again.' });

export default function DraftEditorExample() {
  const mode = useVariants('New', 'Saved', 'Error');
  const first = { New: '', Saved: 'Use the shared helper here.', Error: 'Rename this file.' }[mode.selected];
  return (
    <Example component="DraftEditor" summary="The editor of one comment. A click outside closes it and keeps the words." variants={mode}>
      <div className="grid w-full min-w-0 max-w-sm">
        <Note key={mode.selected} id={mode.selected} first={first} onSave={mode.selected === 'Error' ? refuse : undefined} />
      </div>
    </Example>
  );
}
