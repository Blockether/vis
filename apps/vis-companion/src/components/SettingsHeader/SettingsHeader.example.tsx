import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Switch } from '@/components/Switch';
import { Text } from '@/components/Text';
import { Example, Preview } from '@/design/Example';
import { SettingsHeader } from './SettingsHeader';

export const group = 'Settings';

export default function SettingsHeaderExample() {
  const [isOpen, setOpen] = useState(false);
  const [isOn, setOn] = useState(true);
  const [fold, setFold] = useState(true);
  const [action, setAction] = useState(true);
  const disclosure = { isOpen, onToggle: () => setOpen(!isOpen), label: isOpen ? 'Hide' : 'Show' };
  return (
    <Example component="SettingsHeader" summary="A settings heading can expand a section and control a separate switch.">
      <Preview controls={<>
        <Checkbox checked={fold} onCheckedChange={setFold}>Disclosure</Checkbox>
        <Checkbox checked={action} onCheckedChange={setAction}>Switch</Checkbox>
      </>}>
        <div className="settings-view w-full min-w-0 border border-edge">
          <SettingsHeader disclosure={fold ? disclosure : undefined}
            action={action && <Switch label="Notifications" checked={isOn} onCheckedChange={setOn} />}>
            <Text variant="band" className="min-w-0 flex-auto truncate">Notifications</Text>
          </SettingsHeader>
          {fold && isOpen && <div className="settings-expanded"><Text variant="description">Messages and mentions</Text></div>}
        </div>
      </Preview>
    </Example>
  );
}
