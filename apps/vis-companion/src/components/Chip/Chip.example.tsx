import { useState } from 'react';
import { Button } from '@/components/Button';
import { Checkbox } from '@/components/Checkbox';
import { FileTypeIcon } from '@/components/Icons';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { iconSize } from '@/lib/ui/classes';
import { Chip } from './Chip';

export const group = 'Controls';

export default function ChipExample() {
  const size = useVariants('Default', 'Inline');
  const inline = size.selected === 'Inline';
  const [icon, setIcon] = useState(true);
  const [clickable, setClickable] = useState(true);
  const [disabled, setDisabled] = useState(false);
  const [state, setState] = useState<'ready' | 'open' | 'removed'>('ready');
  return (
    <Example component="Chip" summary="The label can open a file. Only the cross removes it." variants={size}>
      <Preview controls={<>
        <Checkbox checked={icon} onCheckedChange={setIcon}>Icon</Checkbox>
        <Checkbox checked={clickable} onCheckedChange={setClickable}>Clickable</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </>}>
        {state === 'removed' ? (
          <Button variant="outline" onClick={() => setState('ready')}>Restore file</Button>
        ) : (
          <Chip size={inline ? 'inline' : 'default'} disabled={disabled}
            leadingIcon={icon ? <FileTypeIcon path="brief.pdf" className={inline ? iconSize.chip : iconSize.mark} /> : undefined}
            onClick={clickable ? () => setState('open') : undefined}
            removeLabel="Remove brief.pdf" onRemove={() => setState('removed')}>
            brief.pdf
          </Chip>
        )}
        {state === 'open' && clickable && <span role="status" className="type-ui text-dialog-hint">File opened</span>}
      </Preview>
    </Example>
  );
}
