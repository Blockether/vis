import { useState } from 'react';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { SettingsChoiceDisclosure } from './SettingsChoiceDisclosure';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';
const engines = [{ id: 'device', name: 'This device', sub: 'System voice' }, { id: 'machine', name: 'Studio', sub: 'Ready' }];

export default function SettingsChoiceDisclosureExample() {
  const [engine, setEngine] = useState('device');
  const [open, setOpen] = useState<string | undefined>('device');
  return (
    <Example component="SettingsChoiceDisclosure" summary="One choice of a list. The name selects it, the arrow shows its own settings.">
      <div className={frame}>
        {engines.map(({ id, name, sub }) => (
          <div key={id}>
            <SettingsChoiceDisclosure title={name} sub={sub} isSelected={engine === id} isOpen={open === id} controls={`choice-${id}`}
              onSelect={() => setEngine(id)} onToggle={() => setOpen(open === id ? undefined : id)} />
            <div id={`choice-${id}`} hidden={open !== id} className="settings-expanded"><Text variant="description">Settings of {name}</Text></div>
          </div>
        ))}
      </div>
    </Example>
  );
}
