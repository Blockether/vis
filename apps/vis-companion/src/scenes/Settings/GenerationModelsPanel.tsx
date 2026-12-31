import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { useEffect, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import type { GatewayClient } from '@/lib/gateway';
import type { GenerationModels } from '@/lib/wire.generated';
import { GenerationIcon, RefreshIcon } from '@/components/Icons/Icons';
import { SettingsDisclosure } from '@/components/SettingsDisclosure/SettingsDisclosure';
import { modelCount } from './model-count';
import { SettingsItemList } from '@/components/SettingsItemList/SettingsItemList';

type Client = Pick<GatewayClient, 'generationModels'>;

// The gateway runs one probe at a time, even if the panel closes mid-request.
const probes = new WeakMap<Client, Promise<GenerationModels>>();

function readCatalog(client: Client) {
  const pending = probes.get(client);
  if (pending) return pending;
  const probe = client.generationModels().finally(() => { probes.delete(client); });
  probes.set(client, probe);
  return probe;
}

function backendHint({ id, available, media }: GenerationModels['backends'][number]) {
  if (id === 'mlx') return available ? 'Text only.' : 'Set up the MLX runtime on an Apple Silicon Mac.';
  if (!available) return 'Install matching libllama and GGML libraries on the gateway.';
  return media ? 'Text and media.' : 'Text only. Add matching libmtmd for media.';
}

function modelLabel(model: GenerationModels['models'][number], catalog: GenerationModels) {
  const mlx = model.backend === 'mlx';
  if (!model.available) return `${mlx ? 'MLX safetensors' : 'GGUF'} · backend unavailable`;
  if (mlx) return 'MLX safetensors · text only';
  if (!model.projector) return 'GGUF · text only';
  return catalog.backends.some((backend) => backend.id === model.backend && backend.media)
    ? 'GGUF with media projector' : 'GGUF · projector present, media unavailable';
}

export function GenerationModelsPanel({ defaultOpen = false, client }: { defaultOpen?: boolean; client: Client }) {
  const [result, setResult] = useState<{ client: Client; refresh: number; catalog: GenerationModels | null }>();
  const [expanded, setExpanded] = useState(defaultOpen);
  const [refresh, setRefresh] = useState(0);
  const catalog = result?.client === client && result.refresh === refresh ? result.catalog : undefined;
  const failed = catalog === null;
  useEffect(() => {
    let active = true;
    function finish(catalog: GenerationModels | null) {
      if (active) setResult({ client, refresh, catalog });
    }
    void readCatalog(client).then((value) => {
      finish(Array.isArray(value.backends) && Array.isArray(value.models) ? value : null);
    }).catch(() => finish(null));
    return () => { active = false; };
  }, [client, refresh]);

  return (
    <>
      <SettingsDisclosure icon={<GenerationIcon className="size-(--icon-row)" />} label="Generation"
        value={modelCount(catalog?.models.length, failed)}
        isOpen={expanded} onClick={() => setExpanded(!expanded)} />
      {expanded && (
        <SettingsItemList className="settings-expanded pl-(--layout-indent)">
          {catalog?.backends.length === 0 && (
            <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-sm)">No generation backends detected.</Text>
          )}
          {catalog?.backends.map((backend) => (
            <div key={backend.id} className="flex min-h-(--layout-row) items-center px-(--layout-gutter)">
              <Text variant="label">{backend.id === 'mlx' ? 'MLX' : backend.id}</Text>
              <SettingInfo label={backend.id} hint={(
                <>
                  {backendHint(backend)}
                  <span className="block">Devices: {backend.devices.join(', ') || 'none detected'}</span>
                  {backend.reason && <span className="block">{backend.reason}</span>}
                </>
              )} />
              <Text variant="setting-value" className="ml-auto">{backend.available ? 'Ready' : 'Unavailable'}</Text>
            </div>
          ))}
          {catalog?.models.length === 0 && (
            <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-sm)">No generation models found.</Text>
          )}
          {catalog?.models.map((model) => (
            <div key={`model:${model.id}`} className="flex min-h-(--layout-row) flex-wrap items-center justify-between gap-(--layout-gap) px-(--layout-gutter)">
              <span className="break-all">{model.id}</span>
              <Text variant="description">{modelLabel(model, catalog)}</Text>
            </div>
          ))}
          <div className="flex flex-wrap items-center justify-between gap-(--layout-gap) px-(--layout-gutter)">
            {failed || !catalog ? (
              <Text role="status" variant="description">{failed ? 'Could not list generation models.' : 'Checking generation models…'}</Text>
            ) : (
              <span className="flex items-center">
                <Text variant="label">Model files</Text>
                <SettingInfo label="Model files" hint={(
                  <>
                    Ready means the backend is available. This check does not test model weights.<br />
                    In the gateway home, use one folder per model:<br />
                    llama.cpp: add <code>models/generation/&lt;id&gt;/model.gguf</code>. For media, add the matching <code>mmproj.gguf</code> beside it.<br />
                    MLX (Apple Silicon, text only): put <code>config.json</code>, <code>tokenizer.json</code>, <code>tokenizer_config.json</code> and the <code>*.safetensors</code> weights in <code>models/generation/&lt;id&gt;/</code>.
                  </>
                )} />
              </span>
            )}
            <Button variant="plain" className="grid size-9 place-items-center text-dialog-hint hover:text-white" aria-label={failed ? 'Retry' : 'Refresh'} disabled={!catalog && !failed} onClick={() => setRefresh((n) => n + 1)}><RefreshIcon /></Button>
          </div>
        </SettingsItemList>
      )}
    </>
  );
}
