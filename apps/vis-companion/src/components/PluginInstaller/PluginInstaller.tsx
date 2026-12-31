import { FileInput } from '@/components/Input/Input';
import { PluginPermissions } from '@/components/PluginPermissions/PluginPermissions';
import { PluginIcon } from '@/components/Icons/Icons';
import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { key, type usePluginCatalog } from '@/plugins/use-plugin-catalog';

type Installer = Pick<ReturnType<typeof usePluginCatalog>,
  'entries' | 'candidate' | 'input' | 'inspect' | 'error' | 'close' | 'busy' | 'install'>;

export function PluginInstaller({ catalog }: { catalog: Installer }) {
  const { entries, candidate, input, inspect, error, close, busy, install } = catalog;
  const manifest = candidate?.manifest;
  const previous = manifest && entries.get(key(manifest.id));
  return <>
    {/* Mobile file pickers can hide custom extensions when accept is set. */}
    <FileInput ref={input} aria-label="Plugin package" onFiles={([file]) => void inspect(file)} />
    {(error || manifest) && <Dialog variant="fit" onOpenChange={close}>
      <DialogContent title="Install plugin" onClose={busy ? undefined : close} manageFocus>
        <div className="flex flex-col gap-(--layout-md) overflow-auto p-(--layout-gutter) type-ui wrap-anywhere">
          {error && <Alert role="alert" variant="destructive">{error}</Alert>}
          {manifest && <>
            <h2 className="flex items-center gap-(--layout-sm) emphasis-heading">
              <PluginIcon name={manifest.icon} className={iconSize.action} />{manifest.title}
              <span className="ml-auto type-control-caption text-dialog-hint">{manifest.version}</span>
            </h2>
            <p>{manifest.description}</p>
            {previous && <p className="emphasis-heading">
              This replaces {previous.title} {previous.version} on every device.{previous.disabled && ' It stays disabled.'}
            </p>}
            <p>This plugin can access retained data for the ID <strong>{manifest.id}</strong>.</p>
            <p>Only install packages you trust. Enabled plugins run code on your gateway and in a sandboxed view on your devices.</p>
            {Boolean(previous?.network?.length) && <p className="emphasis-heading">This update resets all network permissions.</p>}
            {manifest.network && manifest.network.length > 0 && <section>
              <h3 className="emphasis-heading">Network requests</h3>
              <p className="text-dialog-hint">Access starts off. Allow individual server actions in Settings → Plugins.</p>
              <PluginPermissions rules={manifest.network} />
            </section>}
            <p className="text-dialog-hint">Agent access stays off until you enable it for a session.</p>
          </>}
          <div className="flex flex-wrap justify-end gap-(--layout-sm)">
            <Button variant="cancel" disabled={busy} onClick={close}>Cancel</Button>
            {manifest && <Button disabled={busy} onClick={() => void install()}>
              {busy ? 'Installing…' : 'Install ' + manifest.title}
            </Button>}
          </div>
        </div>
      </DialogContent>
    </Dialog>}
  </>;
}
