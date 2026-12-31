import { lazy, Suspense, useState, type RefObject } from 'react';
import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { InfoIcon, PluginIcon, RefreshIcon, TrashIcon, UploadIcon } from '@/components/Icons/Icons';
import { PanelLoading } from '@/components/PanelLoading/PanelLoading';
import { PluginInstaller } from '@/components/PluginInstaller/PluginInstaller';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { Select } from '@/components/Select/Select';
import { SettingsPanel } from '@/components/SettingsPanel/SettingsPanel';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { machineLabel } from '@/lib/fleet';
import { clientFor, type GatewayClient } from '@/lib/gateway';
import type { PluginTarget } from '@/lib/open-settings';
import type { GatewayConn } from '@/lib/types';
import { iconSize, pickerFrame } from '@/lib/ui/classes';
import type { PluginManifest } from '@/lib/wire.generated';
import { key, usePluginCatalog } from '@/plugins/use-plugin-catalog';

const PluginPanel = lazy(() => import('@/scenes/PluginPanel/PluginPanel').then(module => ({ default: module.PluginPanel })));

type Props = {
  gateways: GatewayConn[];
  initial?: string;
  session?: RefObject<PluginTarget | null>;
  onClose?: () => void;
};

export function PluginSettings({ gateways, initial, session, onClose }: Props) {
  const owners = gateways.filter(conn => !clientFor(conn).isMember);
  const [selected, select] = useState(initial);
  const machine = owners.find(conn => conn.url === selected) ?? owners[0];
  if (!machine) return <SettingsPanel title="Plugins">
    <Text as="p" variant="description" className="p-(--layout-gutter)">
      Connect a machine as its owner to manage plugins.
    </Text>
  </SettingsPanel>;
  return <>
    <SettingsPanel title="Plugins">
      <div className="flex flex-wrap items-center justify-between gap-(--layout-gap) px-(--layout-gutter) py-(--layout-md)">
        <div className="min-w-0 flex-1 wrap-anywhere">
          <Text as="p" variant="label">{owners.length > 1 ? 'Machine' : machineLabel(machine)}</Text>
          <Text as="p" variant="description">Changes apply to all devices on this gateway.</Text>
        </div>
        {owners.length > 1 && <Select className={pickerFrame} aria-label="Plugin machine" value={machine.url}
          options={owners.map(conn => ({ label: machineLabel(conn), value: conn.url }))} onValueChange={select} />}
      </div>
    </SettingsPanel>
    <InstalledPlugins key={machine.url} client={clientFor(machine)} session={session} onClose={onClose} />
  </>;
}

type Detail = { kind: 'about' | 'open' | 'remove'; manifest: PluginManifest };

function InstalledPlugins({ client, session, onClose }: Pick<Props, 'session' | 'onClose'> & { client: GatewayClient }) {
  const catalog = usePluginCatalog(client, true);
  const { entries, loaded, failure } = catalog;
  const [search, setSearch] = useState('');
  const [detail, show] = useState<Detail>();
  const [saving, save] = useState('');
  const [error, fail] = useState('');
  const [reloading, reload] = useState(false);
  const busy = !!saving || catalog.busy;
  const needle = search.trim().toLowerCase();
  const installed = [...entries.values()].sort((a, b) => a.title.localeCompare(b.title));
  const plugins = installed.filter(item =>
    [item.title, item.id, item.description].some(text => text.toLowerCase().includes(needle)));
  const enabled = installed.filter(item => !item.disabled).length;
  const selected = detail && entries.get(key(detail.manifest.id));
  const current = selected && selected.digest === detail?.manifest.digest ? selected : undefined;
  const dismiss = () => show(undefined);

  async function change(manifest: PluginManifest, op: 'enable' | 'disable' | 'uninstall') {
    if (busy) return;
    save(manifest.id);
    fail('');
    try {
      await catalog.change(manifest, op);
    } catch (reason) {
      fail(reason instanceof Error ? reason.message : 'Could not change this plugin.');
      void catalog.refresh();
    }
    save('');
  }

  function open(manifest: PluginManifest) {
    if (onClose && session?.current?.client === client) {
      session.current.open(key(manifest.id));
      onClose();
    } else show({ kind: 'open', manifest });
  }

  return <>
    <PluginInstaller catalog={catalog} />
    <SettingsPanel title="Installed plugins" meta={entries.size ? enabled + ' of ' + entries.size + ' enabled' : undefined}
      action={<Button variant="ghost" size="icon" className="edge-end-action" aria-label="Reload plugins" title="Reload plugins"
        disabled={busy || reloading} onClick={() => {
          fail('');
          reload(true);
          void catalog.refresh().finally(() => reload(false));
        }}><RefreshIcon isBusy={reloading} /></Button>}>
      <div className="flex items-center pe-(--layout-gutter)">
        <SearchInput className="ms-(--layout-gutter) flex-1" aria-label="Search plugins" placeholder="Search" value={search}
          clearOnEscape onClear={() => setSearch('')} onChange={event => setSearch(event.target.value)} />
        <Button disabled={busy} onClick={() => catalog.choose()} leadingIcon={<UploadIcon className={iconSize.row} />}>
          Install from file
        </Button>
      </div>
      {(error || failure) && <Alert role="alert" variant="destructive">{error || failure}</Alert>}
      {!loaded && <PanelLoading label="Loading plugins…" />}
      {loaded && !failure && !plugins.length && <Text variant="description" as="p" role="status" className="p-(--layout-gutter) wrap-anywhere">
        {entries.size ? 'No plugins match “' + search + '”.' : 'No plugins installed. Choose a trusted .visplugin file to get started.'}
      </Text>}
      <ul className="@container divide-y divide-edge px-(--layout-gutter)">
        {plugins.map(item => (
          <li key={item.id} className="flex flex-wrap items-center gap-x-(--layout-lg) gap-y-(--layout-md) py-(--layout-md)">
            <div className="flex min-w-0 flex-1 items-start gap-(--layout-gap)">
              <PluginIcon name={item.icon} className={iconSize.action} />
              <div className="min-w-0 flex-1 wrap-anywhere">
                <div className="flex flex-wrap items-baseline gap-x-(--layout-sm)">
                  <Text as="h4" variant="label">{item.title}</Text>
                  <Text variant="meta">{item.version}</Text>
                </div>
                <Text variant="description" as="p">{item.description}</Text>
              </div>
            </div>
            <div className="icon-row flex items-center @max-md:order-last @max-md:w-full @max-md:justify-end">
              {!item.disabled && <Button variant="outline" aria-label={'Open ' + item.title}
                disabled={busy} onClick={() => open(item)}>Open</Button>}
              <Button variant="ghost" size="icon" title="About and permissions" aria-label={'About ' + item.title}
                onClick={() => show({ kind: 'about', manifest: item })}><InfoIcon /></Button>
              <Button variant="ghost" size="icon" title="Update from file" aria-label={'Update ' + item.title + ' from file'}
                disabled={busy} onClick={() => catalog.choose(item)}><UploadIcon /></Button>
              <Button variant="ghost" size="icon" title="Uninstall" aria-label={'Uninstall ' + item.title}
                disabled={busy} onClick={() => show({ kind: 'remove', manifest: item })}><TrashIcon /></Button>
            </div>
            <Switch label={item.title} checked={!item.disabled} disabled={busy} isBusy={saving === item.id}
              onCheckedChange={value => void change(item, value ? 'enable' : 'disable')} />
          </li>
        ))}
      </ul>
      {entries.size > 0 && <Text variant="description" as="p" className="px-(--layout-gutter) py-(--layout-md)">
        Disabling a plugin closes its tabs and stops agent access. Your data stays on this gateway.
      </Text>}
    </SettingsPanel>
    {current && detail?.kind === 'about' && <Dialog variant="fit" onOpenChange={dismiss}>
      <DialogContent title={'About ' + current.title} onClose={dismiss} manageFocus>
        <div className="flex flex-col gap-(--layout-md) overflow-auto p-(--layout-gutter) type-ui wrap-anywhere">
          <Text as="p" variant="description">{current.id} · {current.version}</Text>
          <p>{current.description}</p>
          <Text as="h4" variant="label">Permissions</Text>
          <p>This plugin runs code on your gateway and displays a sandboxed view. It can read and change its stored data.</p>
          {current.actions.length ? <>
            <Text as="h4" variant="label">Agent actions</Text>
            <p>Access is off by default. Allow an agent in a session from the plugin tab.</p>
            <dl className="space-y-(--layout-sm)">
              {current.actions.map(action => <div key={action.kind}>
                <dt className="face-code">{action.kind}({action.params.join(', ')})</dt>
                <dd className="text-dialog-hint">{action.description}</dd>
              </div>)}
            </dl>
          </> : <p>This plugin declares no agent actions.</p>}
        </div>
      </DialogContent>
    </Dialog>}
    {current && detail?.kind === 'remove' && <Dialog variant="fit" onOpenChange={dismiss}>
      <DialogContent title={'Uninstall ' + current.title + '?'} onClose={dismiss} manageFocus>
        <div className="flex flex-col gap-(--layout-md) p-(--layout-gutter) type-ui wrap-anywhere">
          <p>This removes the plugin from all devices on this gateway. Vis keeps its data for a future installation with the same ID.</p>
          <div className="flex flex-wrap justify-end gap-(--layout-sm)">
            <Button variant="cancel" onClick={dismiss}>Cancel</Button>
            <Button variant="danger" onClick={() => { dismiss(); void change(current, 'uninstall'); }}>Uninstall</Button>
          </div>
        </div>
      </DialogContent>
    </Dialog>}
    {current && detail?.kind === 'open' && !current.disabled && <Dialog variant="split" onOpenChange={dismiss}>
      <DialogContent title={current.title} onClose={dismiss} manageFocus>
        <Suspense fallback={<PanelLoading label={'Loading ' + current.title + '…'} />}>
          <PluginPanel client={client} manifest={current} active onUninstalled={catalog.remove} />
        </Suspense>
      </DialogContent>
    </Dialog>}
  </>;
}
