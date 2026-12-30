import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { PlusIcon } from '@/components/Icons/Icons';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { Example, Row } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { SettingsBandsOpen } from './settings-layout-context';
import { ConnectionPanel, SettingsColumn, SettingsLoading, SettingsPanel, SettingsSection } from './SettingsLayout';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';
const values = ['Language', 'Region'] as const;

function Values() {
  return values.map((name) => (
    <div key={name} className="flex min-h-(--layout-row) items-center justify-between px-(--layout-gutter)">
      <Text variant="label">{name}</Text><Text variant="setting-value">Automatic</Text>
    </div>
  ));
}

export default function SettingsLayoutExample() {
  const [isOpen, setOpen] = useState(true);
  const [isOn, setOn] = useState(true);
  const [servers, setServers] = useState(1);
  return (
    <Example component="SettingsLayout" summary="The columns, bands and panels of the settings pages.">
      <Row label="column">
        <div className={frame}>
          <SettingsColumn title="This app" context="Appearance" meta="2 settings"
            disclosure={{ isOpen, onToggle: () => setOpen(!isOpen), label: isOpen ? 'Hide this app' : 'Show this app' }}>
            <Values />
          </SettingsColumn>
        </div>
      </Row>
      <Row label="section">
        <div className={frame}>
          <SettingsSection title="General" defaultOpen>
            <SettingsPanel title="Locale"><Values /></SettingsPanel>
            <SettingsPanel title="Advanced" isFoldable><Values /></SettingsPanel>
          </SettingsSection>
        </div>
      </Row>
      <Row label="panels">
        <div className={frame}>
          <SettingsPanel title="Closed" meta="2 settings"><Values /></SettingsPanel>
          <SettingsPanel title="Notifications" action={<Switch label="Notifications" checked={isOn} onCheckedChange={setOn} />}>{null}</SettingsPanel>
          <SettingsPanel title="Servers" note="for all sessions" action={
            <Button variant="ghost" size="icon" aria-label="Add server" onClick={() => setServers(servers + 1)}><PlusIcon className={iconSize.action} /></Button>
          }>
            <Text as="p" variant="description" className="px-(--layout-gutter)">Servers: {servers}</Text>
          </SettingsPanel>
        </div>
      </Row>
      <Row label="connection">
        <div className={frame}>
          <SettingsBandsOpen.Provider value>
            <ConnectionPanel machine="Studio"><Text variant="description">Scan the pairing code on that machine.</Text></ConnectionPanel>
          </SettingsBandsOpen.Provider>
        </div>
      </Row>
      <Row label="loading"><div className={frame}><SettingsLoading /></div></Row>
    </Example>
  );
}
