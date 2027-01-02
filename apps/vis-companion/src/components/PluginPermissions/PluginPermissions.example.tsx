import { useState } from 'react';
import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import type { PluginNetworkRule } from '@/lib/wire.generated';
import { PluginPermissions } from './PluginPermissions';

export const group = 'Settings';

const rules: PluginNetworkRule[] = [
  { action: 'fetch', method: 'GET', url: 'https://public.example/notes' },
  { action: 'publish', method: 'POST', url: 'https://api.example/notes', bearer: true },
];

export default function PluginPermissionsExample() {
  const mode = useVariants('Installed', 'Saving', 'Preview');
  const [grants, set] = useState(['fetch']);
  return (
    <Example component="PluginPermissions" summary="A gateway owner can allow a single request for each server action." variants={mode}>
      <div className="w-full min-w-0">
        {mode.selected === 'Preview' ? <PluginPermissions rules={rules} /> : (
          <PluginPermissions rules={rules} grants={grants} pending={mode.selected === 'Saving' ? 'publish' : undefined}
            onChange={(name, allowed) => set(previous => allowed ? [...previous, name] : previous.filter(item => item !== name))} />
        )}
      </div>
    </Example>
  );
}
