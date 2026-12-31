import { useRef, useState, type ComponentProps } from 'react';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import type { PluginPackage } from '@/lib/wire.generated';
import { PluginInstaller } from './PluginInstaller';

export const group = 'Overlays';

const manifest = {
  id: 'notes', title: 'Notes', description: 'Short notes beside a session.', version: '1.2.0',
  icon: 'plugin', surfaces: ['sidebar'], actions: [],
};
const sample: PluginPackage = { manifest, web: '', backend: '' };
const badPackage = 'Choose a valid .visplugin package.';

/** The catalog of the app, without a gateway: an install only waits and closes. */
function useSampleCatalog(): ComponentProps<typeof PluginInstaller>['catalog'] & {
  choose: () => void;
  remove: (id: string) => void;
} {
  const input = useRef<HTMLInputElement>(null);
  const [entries, setEntries] = useState<ComponentProps<typeof PluginInstaller>['catalog']['entries']>(new Map());
  const [candidate, setCandidate] = useState<PluginPackage>();
  const [error, setError] = useState('');
  const [busy, setBusy] = useState(false);
  function close() {
    if (busy) return;
    setCandidate(undefined);
    setError('');
  }
  return {
    entries, candidate, input, error, busy, close,
    choose: () => input.current?.click(),
    remove: () => setEntries(new Map()),
    inspect: async (file) => { if (file.name.endsWith('.visplugin')) setCandidate(sample); else setError(badPackage); },
    install: async () => {
      setBusy(true);
      await new Promise((done) => setTimeout(done, 1_000));
      setBusy(false);
      setCandidate(undefined);
      setEntries(new Map([['plugin:notes', manifest]]));
    },
  };
}

export default function PluginInstallerExample() {
  const catalog = useSampleCatalog();
  const isInstalled = catalog.entries.size > 0;
  const open = (name: string) => void catalog.inspect(new File([], name));
  return (
    <Example component="PluginInstaller" summary="Asks before a plugin package runs code on the gateway.">
      <Button aria-haspopup="dialog" onClick={() => open('notes.visplugin')}>{isInstalled ? 'Replace Notes' : 'Install Notes'}</Button>
      <Button variant="outline" aria-haspopup="dialog" onClick={() => open('notes.zip')}>Open a wrong file</Button>
      <Button variant="outline" onClick={catalog.choose}>Choose a file</Button>
      {isInstalled && <Button variant="cancel" onClick={() => catalog.remove(manifest.id)}>Remove Notes</Button>}
      <Text variant="description" className="w-full">{isInstalled ? 'Notes is installed.' : 'No plugin is installed.'}</Text>
      <PluginInstaller catalog={catalog} />
    </Example>
  );
}
