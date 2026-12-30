import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { PlusIcon } from '@/components/Icons/Icons';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { SettingsPanel } from './SettingsPanel';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function SettingsPanelExample() {
  const [isOn, setOn] = useState(true);
  const [servers, setServers] = useState(1);
  return (
    <Example component="SettingsPanel" summary="One block of settings: closed, with an action, or with a note.">
      <div className={frame}>
        <SettingsPanel title="Closed" meta="2 settings"><Text as="p" variant="description" className="px-(--layout-gutter)">Language and region</Text></SettingsPanel>
        <SettingsPanel title="Notifications" action={<Switch label="Notifications" checked={isOn} onCheckedChange={setOn} />}>{null}</SettingsPanel>
        <SettingsPanel title="Servers" note="for all sessions" action={
          <Button variant="ghost" size="icon" aria-label="Add server" onClick={() => setServers(servers + 1)}><PlusIcon className={iconSize.action} /></Button>
        }>
          <Text as="p" variant="description" className="px-(--layout-gutter)">Servers: {servers}</Text>
        </SettingsPanel>
      </div>
    </Example>
  );
}
