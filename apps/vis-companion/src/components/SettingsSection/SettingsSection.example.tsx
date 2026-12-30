import { useState } from 'react';
import { DecisionIcon, GenerationIcon, SpeakerIcon, TimerIcon } from '@/components/Icons/Icons';
import { ItemChoiceCell } from '@/components/Item/Item';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { Example, Row } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { ModelDisclosure, SettingsChoiceDisclosure, SettingsChoiceGroup, SettingsDisclosure, SettingsGroup, SettingsHeader, SettingsItemList } from './SettingsSection';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';
const engines = [{ id: 'device', name: 'This device', sub: 'System voice' }, { id: 'machine', name: 'Studio', sub: 'Ready' }] as const;
const voices = ['Calm', 'Clear', 'Bright'] as const;

function Speech() {
  const [isOpen, setOpen] = useState(true);
  const [engine, setEngine] = useState<string>('device');
  const [unfolded, setUnfolded] = useState<string | undefined>('device');
  const [voice, setVoice] = useState<string>('Calm');
  return (
    <SettingsGroup title="Speech">
      <SettingsDisclosure icon={<SpeakerIcon className={iconSize.row} />} label="Text to speech" status="error"
        value={engines.find(({ id }) => id === engine)?.name ?? ''} isOpen={isOpen} onClick={() => setOpen(!isOpen)} />
      {isOpen && (
        <SettingsItemList className="settings-expanded pl-(--layout-indent)">
          {engines.map(({ id, name, sub }) => (
            <div key={id}>
              <SettingsChoiceDisclosure title={name} sub={sub} isSelected={engine === id} isOpen={unfolded === id} controls={`example-${id}`}
                onSelect={() => setEngine(id)} onToggle={() => setUnfolded(unfolded === id ? undefined : id)} />
              <div id={`example-${id}`} hidden={unfolded !== id} className="settings-expanded">
                <SettingsChoiceGroup label="Voices" status="saving" isNested>
                  <div className="grid gap-(--layout-pixel) bg-edge">
                    {voices.map((name) => <ItemChoiceCell key={name} title={name} sub="English" isLeaf selected={voice === name} onClick={() => setVoice(name)} />)}
                  </div>
                </SettingsChoiceGroup>
              </div>
            </div>
          ))}
        </SettingsItemList>
      )}
    </SettingsGroup>
  );
}

function Models() {
  const [open, setOpen] = useState<string>();
  const toggle = (name: string) => ({ isOpen: open === name, onClick: () => setOpen(open === name ? undefined : name) });
  return (
    <SettingsGroup title="Models">
      <ModelDisclosure icon={<GenerationIcon className={iconSize.row} />} label="Generation" count={3} failed={false} {...toggle('Generation')} />
      <ModelDisclosure icon={<DecisionIcon className={iconSize.row} />} label="Decision" failed={false} {...toggle('Decision')} />
      <ModelDisclosure icon={<TimerIcon className={iconSize.row} />} label="Embedding" failed {...toggle('Embedding')} />
      {open && <SettingsItemList className="settings-expanded px-(--layout-gutter)"><Text variant="description">{open} models</Text></SettingsItemList>}
    </SettingsGroup>
  );
}

function Headers() {
  const [isOpen, setOpen] = useState(false);
  const [isOn, setOn] = useState(true);
  const disclosure = { isOpen, onToggle: () => setOpen(!isOpen), label: isOpen ? 'Hide' : 'Show' };
  const action = <Switch label="Notifications" checked={isOn} onCheckedChange={setOn} />;
  const title = (name: string) => <Text variant="band" className="min-w-0 flex-auto truncate">{name}</Text>;
  return (
    <>
      <SettingsHeader>{title('Title only')}</SettingsHeader>
      <SettingsHeader action={action}>{title('With an action')}</SettingsHeader>
      <SettingsHeader disclosure={disclosure}>{title('With a fold')}</SettingsHeader>
      <SettingsHeader disclosure={disclosure} action={action}>{title('With both')}</SettingsHeader>
    </>
  );
}

export default function SettingsSectionExample() {
  return (
    <Example component="SettingsSection" summary="The rows of a settings page: headers, groups, folds and choices.">
      <Row label="headers"><div className={frame}><Headers /></div></Row>
      <Row label="choices"><div className={frame}><Speech /></div></Row>
      <Row label="models"><div className={frame}><Models /></div></Row>
    </Example>
  );
}
