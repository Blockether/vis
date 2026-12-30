import { useState } from 'react';
import { DecisionIcon, GenerationIcon, TimerIcon } from '@/components/Icons/Icons';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { ModelDisclosure } from './ModelDisclosure';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function ModelDisclosureExample() {
  const [open, setOpen] = useState<string>();
  const toggle = (name: string) => ({ isOpen: open === name, onClick: () => setOpen(open === name ? undefined : name) });
  return (
    <Example component="ModelDisclosure" summary="A row that counts the models of one kind and opens their list.">
      <div className={frame}>
        <ModelDisclosure icon={<GenerationIcon className={iconSize.row} />} label="Generation" count={3} failed={false} {...toggle('Generation')} />
        <ModelDisclosure icon={<DecisionIcon className={iconSize.row} />} label="Decision" failed={false} {...toggle('Decision')} />
        <ModelDisclosure icon={<TimerIcon className={iconSize.row} />} label="Embedding" failed {...toggle('Embedding')} />
        {open && <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-sm)">{open} models</Text>}
      </div>
    </Example>
  );
}
