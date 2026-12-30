import { PluginIcon } from '@/components/Icons/Icons';
import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { key, type usePluginCatalog } from '@/plugins/use-plugin-catalog';

export function PluginInstaller({ catalog }: { catalog: ReturnType<typeof usePluginCatalog> }) {
  const { entries, candidate, input, inspect, error, close, busy, install } = catalog;
  const manifest = candidate?.manifest;
  return <>
    {/* Mobile file pickers can hide custom extensions when accept is set. */}
    <input ref={input} type="file" hidden aria-label="Plugin package" onChange={event => {
      const file = event.target.files?.[0];
      event.target.value = '';
      if (file) void inspect(file);
    }} />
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
            {entries.has(key(manifest.id)) && <p className="emphasis-heading">
              This replaces {entries.get(key(manifest.id))?.title} on every device.
            </p>}
            <p>This plugin can access retained data for the ID <strong>{manifest.id}</strong>.</p>
            <p>Only install packages you trust. This runs code on your gateway and in a sandboxed view on your devices.</p>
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
