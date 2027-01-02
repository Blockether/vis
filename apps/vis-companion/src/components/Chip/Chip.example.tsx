import { useState } from 'react';
import { Button } from '@/components/Button';
import { ImageIcon, PasteIcon } from '@/components/Icons';
import { Example, Row } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { Chip } from './Chip';

export const group = 'Controls';

function Sample({ inline = false }: { inline?: boolean }) {
  const [state, setState] = useState<'ready' | 'open' | 'removed'>('ready');
  const label = inline ? 'Pasted' : 'Image';
  const item = inline ? 'paste' : 'image';
  if (state === 'removed') {
    return <Button variant="outline" onClick={() => setState('ready')}>Restore {item}</Button>;
  }
  return (
    <div className="flex items-center gap-(--layout-md)">
      <Chip size={inline ? 'inline' : 'default'}
        leadingIcon={inline ? <PasteIcon className={iconSize.chip} /> : <ImageIcon className={iconSize.mark} />}
        onClick={() => setState('open')} removeLabel={`Remove ${item}`} onRemove={() => setState('removed')}>
        {label}
      </Chip>
      <span role="status" className="type-ui text-dialog-hint">{state === 'open' && (inline ? 'Editing paste' : 'Image opened')}</span>
    </div>
  );
}

export default function ChipExample() {
  const [attached, setAttached] = useState(true);
  return (
    <Example component="Chip" summary="Only the cross removes an item. The label can open a preview or show a file name.">
      <Row label="default"><Sample /></Row>
      <Row label="inline"><Sample inline /></Row>
      <Row label="file">
        {attached
          ? <Chip removeLabel="Remove brief.pdf" onRemove={() => setAttached(false)}>brief.pdf</Chip>
          : <Button variant="outline" onClick={() => setAttached(true)}>Restore file</Button>}
      </Row>
      <Row label="disabled"><Chip disabled removeLabel="Remove notes.txt" onRemove={() => {}}>notes.txt</Chip></Row>
    </Example>
  );
}
