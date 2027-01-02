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
  const [disabled, setDisabled] = useState(false);
  const [state, setState] = useState<'ready' | 'open' | 'removed'>('ready');
  return (
    <Example component="Chip" summary="Press the file name to open it or the cross to remove it." variants={size}>
      <Preview controls={<Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>}>
        {state === 'removed' ? (
          <Button variant="outline" onClick={() => setState('ready')}>Restore file</Button>
        ) : (
          <span className="relative inline-flex min-w-0 justify-center">
            <Chip size={inline ? 'inline' : 'default'} disabled={disabled}
              leadingIcon={<FileTypeIcon path="brief.pdf" className={inline ? iconSize.chip : iconSize.action} />}
              onClick={() => setState('open')}
              removeLabel="Remove brief.pdf" onRemove={() => setState('removed')}>
              brief.pdf
            </Chip>
            {state === 'open' && <span role="status" className="absolute bottom-full mb-(--layout-xs) whitespace-nowrap type-ui text-dialog-hint">File opened</span>}
          </span>
        )}
      </Preview>
    </Example>
  );
}
