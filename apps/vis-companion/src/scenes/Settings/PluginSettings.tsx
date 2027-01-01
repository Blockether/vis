import { FormLabel } from '@/components/FormLabel/FormLabel';
import { lazy, Suspense, useState, type RefObject } from 'react';
import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { ChevronIcon, InfoIcon, PluginIcon, RefreshIcon, TrashIcon, UploadIcon } from '@/components/Icons/Icons';
import { PanelLoading } from '@/components/PanelLoading/PanelLoading';
import { PluginPermissions } from '@/components/PluginPermissions/PluginPermissions';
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
      <div className="min-w-0 space-y-(--layout-xs) px-(--layout-gutter) py-(--layout-md)">
        {owners.length > 1 ? (
          <FormLabel label="Machine">
            <Select className={pickerFrame} aria-label="Plugin machine" value={machine.url}
              options={owners.map(conn => ({ label: machineLabel(conn), value: conn.url }))} onValueChange={select} />
          </FormLabel>
        ) : <Text as="p" variant="label">{machineLabel(machine)}</Text>}
        <Text as="p" variant="description">Changes apply to all devices on this gateway.</Text>
      </div>
    </SettingsPanel>
    <InstalledPlugins key={machine.url} client={clientFor(machine)} session={session} onClose={onClose} />
  </>;
}

type Detail = { kind: 'about' | 'open' | 'remove' | 'permissions'; manifest: PluginManifest };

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
  // A permissions change rotates the digest. Keep the dialog only for unchanged endpoints.
  const permissions = detail?.kind === 'permissions' && selected?.version === detail.manifest.version
    && JSON.stringify(selected.network) === JSON.stringify(detail.manifest.network) ? selected : undefined;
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
      action={<Button variant="plain" size="icon" className="edge-end-action" aria-label="Reload plugins" title="Reload plugins"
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
                {item.network && item.network.length > 0 && <Button variant="link" aria-haspopup="dialog"
                  className="px-0 underline decoration-dotted underline-offset-2"
                  aria-label={'Network permissions for ' + item.title} onClick={() => show({ kind: 'permissions', manifest: item })}>
                  Network permissions · {item.grants?.length ?? 0}/{item.network.length} allowed
                </Button>}
              </div>
            </div>
            <div className="icon-row flex items-center @max-md:order-last @max-md:w-full @max-md:justify-end">
              {!item.disabled && <Button variant="outline" aria-label={'Open ' + item.title}
                disabled={busy || !item.digest} onClick={() => open(item)}>Open</Button>}
              <Button variant="plain" size="icon" title="About and permissions" aria-label={'About ' + item.title}
                onClick={() => show({ kind: 'about', manifest: item })}><InfoIcon /></Button>
              <Button variant="plain" size="icon" title="Update from file" aria-label={'Update ' + item.title + ' from file'}
                disabled={busy || !item.digest} onClick={() => catalog.choose(item)}><UploadIcon /></Button>
              <Button variant="plain" size="icon" title="Uninstall" aria-label={'Uninstall ' + item.title}
                disabled={busy || !item.digest} onClick={() => show({ kind: 'remove', manifest: item })}><TrashIcon /></Button>
            </div>
            <Switch label={item.title} checked={!item.disabled} disabled={busy || !item.digest} isBusy={saving === item.id}
              onCheckedChange={value => void change(item, value ? 'enable' : 'disable')} />
          </li>
        ))}
      </ul>
      {entries.size > 0 && <Text variant="description" as="p" className="px-(--layout-gutter) py-(--layout-md)">
        Disabling a plugin closes its tabs and stops agent access. Your data stays on this gateway.
      </Text>}
    </SettingsPanel>
    {permissions?.network && <NetworkDialog manifest={permissions} apply={catalog.permissions} dismiss={dismiss} />}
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

function NetworkDialog({ manifest, apply, dismiss }: {
  manifest: PluginManifest;
  apply: ReturnType<typeof usePluginCatalog>['permissions'];
  dismiss: () => void;
}) {
  const [pending, setPending] = useState('');
  const [error, fail] = useState('');
  const [setup, showSetup] = useState(false);
  const tokens = manifest.network?.filter(rule => rule.bearer) ?? [];
  async function change(action: string, allowed: boolean) {
    if (pending) return;
    setPending(action);
    fail('');
    try {
      await apply(manifest, action, allowed);
    } catch {
      fail('Could not update permissions. Reload plugins and try again.');
    }
    setPending('');
  }
  return <Dialog variant="fit" onOpenChange={dismiss}>
    <DialogContent title={'Network permissions for ' + manifest.title} onClose={dismiss} manageFocus>
      <div className="flex flex-col gap-(--layout-md) overflow-auto p-(--layout-gutter) type-ui wrap-anywhere">
        <p>Allow the gateway to send requests for these server actions. The plugin has no direct network access.</p>
        {manifest.disabled && <p className="emphasis-heading">This plugin is disabled. Your choices apply when you enable it.</p>}
        {error && <Alert role="alert" variant="destructive">{error}</Alert>}
        {!pending && !manifest.digest && <Alert role="alert">Permissions saved. Reload plugins to continue.</Alert>}
        <PluginPermissions rules={manifest.network ?? []} grants={manifest.grants} pending={pending}
          disabled={!manifest.digest} onChange={(action, allowed) => void change(action, allowed)} />
        {tokens.length > 0 && <div>
          <Button variant="link" aria-expanded={setup} trailingIcon={<ChevronIcon className={iconSize.mark} open={setup} />}
            onClick={() => showSetup(!setup)}>Token setup</Button>
          {setup && <div className="grid min-w-0 gap-(--layout-sm)">
            <p>Create this private file for each action on the gateway. On Unix use mode 0600. Replace the token locally and renew it when it expires.</p>
            {tokens.map(({ action, method, url }) => <div key={action} className="min-w-0 select-text face-code">
              <p>$VIS_HOME/plugin-tokens/{manifest.id}/{action}.json</p>
              <pre className="whitespace-pre-wrap wrap-anywhere">{JSON.stringify({ method, url, token: 'REPLACE_LOCALLY' }, null, 2)}</pre>
            </div>)}
          </div>}
        </div>}
        <Text as="p" variant="description">Changes apply to all devices on this gateway and turn off agent access. Allow the agent again in its session.</Text>
      </div>
    </DialogContent>
  </Dialog>;
}
