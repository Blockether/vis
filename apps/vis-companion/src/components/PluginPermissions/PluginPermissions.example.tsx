import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { PluginNetworkRule } from '@/lib/wire.generated';
import { PluginPermissions } from './PluginPermissions';

export const group = 'Settings';

const rules: PluginNetworkRule[] = [
  { action: 'fetch', method: 'GET', url: 'https://public.example/notes' },
  { action: 'publish', method: 'POST', url: 'https://api.example/notes', bearer: true },
];

export default function PluginPermissionsExample() {
  const [grants, set] = useState(['fetch']);
  return <Example component="PluginPermissions" summary="A gateway owner can allow a single request for each server action.">
    <Row label="Installed">
      <PluginPermissions rules={rules} grants={grants} onChange={(name, allowed) =>
        set(previous => allowed ? [...previous, name] : previous.filter(item => item !== name))} />
    </Row>
    <Row label="Saving">
      <PluginPermissions rules={rules} grants={grants} pending="publish" onChange={() => {}} />
    </Row>
    <Row label="Install preview"><PluginPermissions rules={rules} /></Row>
  </Example>;
}
