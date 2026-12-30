import { useState } from 'react';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { SettingsHeader } from './SettingsHeader';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';
const title = (name: string) => <Text variant="band" className="min-w-0 flex-auto truncate">{name}</Text>;

export default function SettingsHeaderExample() {
  const [isOpen, setOpen] = useState(false);
  const [isOn, setOn] = useState(true);
  const disclosure = { isOpen, onToggle: () => setOpen(!isOpen), label: isOpen ? 'Hide' : 'Show' };
  const action = <Switch label="Notifications" checked={isOn} onCheckedChange={setOn} />;
  return (
    <Example component="SettingsHeader" summary="The heading of a settings block, with a fold or an action.">
      <div className={frame}>
        <SettingsHeader>{title('Title only')}</SettingsHeader>
        <SettingsHeader action={action}>{title('With an action')}</SettingsHeader>
        <SettingsHeader disclosure={disclosure}>{title('With a fold')}</SettingsHeader>
        <SettingsHeader disclosure={disclosure} action={action}>{title('With both')}</SettingsHeader>
      </div>
    </Example>
  );
}
