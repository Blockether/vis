import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { MarkChip, type ComposerMark, type ComposerMarkCommands } from './MarkChip';

export const group = 'Composer';

const picture = `data:image/svg+xml,${encodeURIComponent('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 4 3"><path fill="gray" d="M0 0h4v3H0z"/></svg>')}`;
const marks: { label: string; mark: ComposerMark }[] = [
  { label: 'picture', mark: { kind: 'image', id: 'i1', token: '[IMAGE:aaaaaaaaaaaa]', name: 'screen.png', src: picture } },
  { label: 'long paste', mark: { kind: 'paste', id: 'bbbbbbbbbbbb', token: '[Pasted:bbbbbbbbbbbb: 48 lines, 2 KB]', name: 'pasted block' } },
  { label: 'design note', mark: { kind: 'paste', id: 'cccccccccccc', token: '[Pasted:cccccccccccc: Design · Session header]', name: 'design note' } },
  { label: 'file', mark: { kind: 'file', token: '@src/lib/router.ts', name: 'src/lib/router.ts' } },
];

export default function MarkChipExample() {
  const [removed, setRemoved] = useState<readonly string[]>([]);
  const [note, setNote] = useState('Press a chip to open it.');
  return (
    <Example component="MarkChip" summary="Staged content in the message box. The label opens it, the cross removes it.">
      {marks.map(({ label, mark }) => {
        const remove = () => { setRemoved([...removed, label]); setNote(`Removed: ${mark.name}`); };
        const commands: ComposerMarkCommands = {
          openPaste: () => setNote(`Opened: ${mark.name}`), removePaste: remove, removeAttachment: remove,
          editAttachment: () => setNote(`Edited: ${mark.name}`),
        };
        return (
          <Row key={label} label={label}>
            {removed.includes(label)
              ? <Button variant="outline" onClick={() => setRemoved(removed.filter((name) => name !== label))}>Put back</Button>
              : <MarkChip mark={mark} commands={commands} onView={() => setNote(`Opened: ${mark.name}`)} />}
          </Row>
        );
      })}
      <p role="status" className="type-ui text-dialog-hint">{note}</p>
    </Example>
  );
}
