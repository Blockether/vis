import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { SettingsPanel } from '@/components/SettingsLayout/SettingsLayout';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import type { SettingLevel } from '@/lib/wire.generated';
import { ScopedSettingsLoading, ScopedSettingsShell } from './ScopedSettingsShell';

export const group = 'Settings';

const levels: { name: string; target: SettingLevel }[] = [
  { name: 'Machine', target: { scope: 'global', label: 'Studio' } },
  { name: 'Project', target: { scope: 'project', label: 'Companion' } },
  { name: 'Session', target: { scope: 'session' } },
];

export default function ScopedSettingsShellExample() {
  const [open, setOpen] = useState<SettingLevel>();
  const [isLoading, setLoading] = useState(false);
  const [isOn, setOn] = useState(true);
  return (
    <Example component="ScopedSettingsShell" summary="The settings dialog of one machine, project or session.">
      {levels.map(({ name, target }) => (
        <Button key={name} aria-haspopup="dialog" onClick={() => setOpen(target)}>{name}</Button>
      ))}
      <Button variant="outline" aria-haspopup="dialog" onClick={() => setLoading(true)}>Loading</Button>
      {isLoading && <ScopedSettingsLoading target={levels[1].target} onClose={() => setLoading(false)} />}
      {open && (
        <ScopedSettingsShell target={open} onClose={() => setOpen(undefined)}>
          <SettingsPanel title="General" headingLevel={3} defaultOpen>
            <div className="flex min-h-(--layout-row) items-center justify-between px-(--layout-gutter)">
              <Text variant="label">Notifications</Text>
              <Switch label="Notifications" checked={isOn} onCheckedChange={setOn} />
            </div>
          </SettingsPanel>
        </ScopedSettingsShell>
      )}
    </Example>
  );
}
