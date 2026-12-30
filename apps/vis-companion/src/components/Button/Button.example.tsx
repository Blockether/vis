import { useState } from 'react';
import { CopyButton } from '@/components/CopyButton/CopyButton';
import { ButtonGlyph, IconPicker, type IconChoice } from '@/design/ButtonIcons';
import { Example } from '@/design/Example';
import { Button } from './Button';

export const group = 'Controls';

const buttonSamples = [
  { variant: 'default', label: 'Save', left: 'SaveIcon', right: 'CheckIcon' },
  { variant: 'outline', label: 'Copy ID', left: 'CopyIcon', right: 'CheckIcon' },
  { variant: 'cancel', label: 'Cancel', left: 'UndoIcon', right: 'CloseIcon' },
  { variant: 'ghost', label: 'Skip', left: 'ArrowOutIcon', right: 'ChevronIcon' },
  { variant: 'danger', label: 'Delete', left: 'TrashIcon', right: 'TrashIcon' },
  { variant: 'info', label: 'Image #1', left: 'ImageIcon', right: 'CloseIcon' },
] as const;

function ButtonRow(sample: typeof buttonSamples[number]) {
  const { variant, label } = sample;
  const [left, setLeft] = useState<IconChoice>({ enabled: variant === 'outline' || variant === 'info', name: sample.left });
  const [right, setRight] = useState<IconChoice>({ enabled: variant === 'cancel' || variant === 'info', name: sample.right });
  const [removed, setRemoved] = useState(false);
  const leadingIcon = left.enabled ? <ButtonGlyph name={left.name} /> : undefined;
  const trailingIcon = right.enabled ? <ButtonGlyph name={right.name} /> : undefined;
  const canRemove = variant === 'info' && right.enabled && right.name === 'CloseIcon' && !removed;
  return (
    <div data-button-example className="grid w-full grid-cols-[min(8rem,38%)_minmax(0,1fr)] items-center gap-x-(--layout-lg) gap-y-(--layout-sm) @lg/preview:grid-cols-[8rem_10rem_auto]">
      <span data-variant-label className="type-ui emphasis-strong">{variant}</span>
      <div data-sample className="flex items-center">
        {variant === 'outline' ? (
          <CopyButton value="session-42" label="Copy session ID" showIcon={left.enabled} leadingIcon={leadingIcon} trailingIcon={trailingIcon}>{label}</CopyButton>
        ) : (
          <Button type="button" variant={variant} leadingIcon={leadingIcon} trailingIcon={trailingIcon}
            trailingAction={canRemove ? { 'aria-label': 'Remove image', onClick: () => setRemoved(true) } : undefined}
            onClick={removed ? () => setRemoved(false) : undefined}>
            {removed ? 'Restore' : label}
          </Button>
        )}
      </div>
      <div className="col-span-2 flex items-center justify-between gap-(--layout-md) @lg/preview:col-span-1 @lg/preview:justify-start @lg/preview:gap-(--layout-xl)">
        <IconPicker variant={variant} side="left" value={left} change={setLeft} />
        <IconPicker variant={variant} side="right" value={right} change={setRight} />
      </div>
    </div>
  );
}

export default function ButtonExample() {
  return (
    <Example component="Button" summary="Choose an icon on either side. Uncheck a side to hide it.">
      {buttonSamples.map(sample => <ButtonRow key={sample.variant} {...sample} />)}
    </Example>
  );
}
