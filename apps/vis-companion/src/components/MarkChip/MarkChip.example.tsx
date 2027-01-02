import { useState } from 'react';
import { Button } from '@/components/Button';
import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { MarkChip, type ComposerMark, type ComposerMarkCommands } from './MarkChip';

export const group = 'Composer';

const picture = `data:image/svg+xml,${encodeURIComponent('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 4 3"><path fill="gray" d="M0 0h4v3H0z"/></svg>')}`;
const marks = {
  Picture: { kind: 'image', id: 'i1', token: '[IMAGE:aaaaaaaaaaaa]', name: 'screen.png', src: picture },
  Paste: { kind: 'paste', id: 'bbbbbbbbbbbb', token: '[Pasted:bbbbbbbbbbbb: 48 lines, 2 KB]', name: 'pasted block' },
  Design: { kind: 'paste', id: 'cccccccccccc', token: '[Pasted:cccccccccccc: Design · Session header]', name: 'design note' },
  File: { kind: 'file', token: '@src/lib/router.ts', name: 'src/lib/router.ts' },
} as const;

function Sample({ mark }: { mark: ComposerMark }) {
  const [removed, setRemoved] = useState(false);
  const [note, setNote] = useState('');
  const remove = () => { setRemoved(true); setNote(''); };
  const open = () => setNote('Opened ' + mark.name);
  const commands: ComposerMarkCommands = {
    openPaste: open, removePaste: remove, removeAttachment: remove,
    editAttachment: () => setNote('Edited ' + mark.name),
  };
  return (
    <>
      {removed
        ? <Button variant="outline" onClick={() => setRemoved(false)}>Put back</Button>
        : <MarkChip mark={mark} commands={commands} onView={open} />}
      {note && <span role="status" className="type-ui text-dialog-hint">{note}</span>}
    </>
  );
}

export default function MarkChipExample() {
  const variants = useVariants('Picture', 'Paste', 'Design', 'File');
  return (
    <Example component="MarkChip" summary="Preview staged content or remove it from the composer." variants={variants}>
      <Sample key={variants.selected} mark={marks[variants.selected]} />
    </Example>
  );
}
