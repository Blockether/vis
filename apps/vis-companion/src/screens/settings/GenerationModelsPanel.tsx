import { useEffect, useState } from 'react';
import { Button } from '@/components/ui/button';
import { Text } from '@/components/ui/text';
import type { GatewayClient } from '../../lib/gateway';
import { SettingsPanel } from './SettingsLayout';
import { SettingsItemList } from './SettingsSection';

type Client = Pick<GatewayClient, 'generationModels'>;

export function GenerationModelsPanel({ client }: { client: Client }) {
  const [catalog, setCatalog] = useState<Awaited<ReturnType<Client['generationModels']>> | null>(null);
  const [failed, setFailed] = useState(false);
  const [refresh, setRefresh] = useState(0);
  useEffect(() => {
    const controller = new AbortController();
    async function read() {
      try {
        const result = await client.generationModels(controller.signal);
        if (!controller.signal.aborted) setCatalog(result);
      } catch {
        if (!controller.signal.aborted) setFailed(true);
      }
    }
    void read();
    return () => controller.abort();
  }, [client, refresh]);

  return (
    <SettingsPanel title="Generation models" isFoldable>
      <SettingsItemList>
        {catalog?.models.map(({ id, projector }) => (
          <div key={id} className="flex flex-wrap justify-between gap-2 px-3 py-2 sm:px-4">
            <span className="break-all">{id}</span>
            <Text variant="description">{projector ? 'GGUF with media projector' : 'GGUF · text only'}</Text>
          </div>
        ))}
        <div className="flex flex-wrap items-center justify-between gap-2 px-3 py-2 sm:px-4">
          <Text as="p" variant="description" role="status">
            {failed ? 'Could not list generation models.' : !catalog ? 'Checking generation models…' : (
              <>In the gateway home, add <code>models/generation/&lt;id&gt;/model.gguf</code>. For media, put the matching <code>mmproj.gguf</code> beside it.</>
            )}
          </Text>
          <Button size="panel" variant="outline" disabled={!catalog && !failed} onClick={() => {
            setFailed(false);
            setCatalog(null);
            setRefresh((n) => n + 1);
          }}>{failed ? 'Retry' : 'Refresh'}</Button>
        </div>
      </SettingsItemList>
    </SettingsPanel>
  );
}
