import { useState } from 'react';
import { ItemChoiceCell } from '@/components/Item/Item';
import { Example, Row } from '@/design/Example';
import { SettingsChoiceGroup } from './SettingsChoiceGroup';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';
const voices = ['Calm', 'Clear'];

export default function SettingsChoiceGroupExample() {
  const [voice, setVoice] = useState('Calm');
  return (
    <Example component="SettingsChoiceGroup" summary="A set of choices under one label, with the state of the last save.">
      {([undefined, 'saving', 'error'] as const).map((status) => (
        <Row key={status ?? 'saved'} label={status ?? 'saved'}>
          <div className={frame}>
            <SettingsChoiceGroup label="Voices" status={status}>
              <div className="grid gap-(--layout-pixel) bg-edge">
                {voices.map((name) => <ItemChoiceCell key={name} title={name} sub="English" isLeaf selected={voice === name} onClick={() => setVoice(name)} />)}
              </div>
            </SettingsChoiceGroup>
          </div>
        </Row>
      ))}
    </Example>
  );
}
