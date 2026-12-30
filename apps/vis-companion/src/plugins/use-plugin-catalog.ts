import { useCallback, useEffect, useRef, useState } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { PluginManifest, PluginPackage } from '../lib/wire.generated';
import type { PluginKind } from '../lib/workspace';
import { isPluginPackage, pluginClient } from './client';

export function key(id: string): PluginKind {
  return `plugin:${id}`;
}

export function usePluginCatalog(client: GatewayClient | undefined, visible: boolean, select: (id: string) => void) {
  const [entries, update] = useState(new Map<PluginKind, PluginManifest>());
  const [candidate, setCandidate] = useState<PluginPackage>();
  const [error, setError] = useState('');
  const [busy, setBusy] = useState(false);
  const input = useRef<HTMLInputElement>(null);
  const pending = useRef<AbortController | null>(null);

  useEffect(() => {
    if (!client?.plugins || !visible) return;
    function refresh() {
      if (!client || document.hidden || pending.current) return;
      const controller = new AbortController();
      pending.current = controller;
      void client.plugins(controller.signal).then(({ plugins }) => {
        if (controller.signal.aborted) return;
        const next = new Map(plugins.map(item => [key(item.id), item]));
        update(previous => {
          return next.size === previous.size && plugins.every(item =>
            JSON.stringify(previous.get(key(item.id))) === JSON.stringify(item)) ? previous : next;
        });
      }).catch(() => {
        // Keep the last known tabs during a temporary disconnect.
      }).finally(() => {
        if (pending.current === controller) pending.current = null;
      });
    }
    refresh();
    const timer = setInterval(refresh, 10000);
    document.addEventListener('visibilitychange', refresh);
    return () => {
      clearInterval(timer);
      document.removeEventListener('visibilitychange', refresh);
      pending.current?.abort();
      pending.current = null;
    };
  }, [client, visible]);

  const remove = useCallback((id: string) => {
    pending.current?.abort();
    update(previous => {
      const next = new Map(previous);
      next.delete(key(id));
      return next;
    });
  }, []);

  function close() {
    if (busy) return;
    setCandidate(undefined);
    setError('');
  }

  async function inspect(file: File) {
    if (file.size > 16 * 1024 * 1024) return setError('Plugin package is too large.');
    try {
      const pkg: unknown = JSON.parse(await file.text());
      if (!isPluginPackage(pkg)) return setError('Choose a valid .visplugin package.');
      setCandidate(pkg);
    } catch {
      setError('Choose a valid .visplugin package.');
    }
  }

  async function install() {
    if (!client || !candidate || busy) return;
    setBusy(true);
    setError('');
    const { manifest } = candidate;
    try {
      const previous = entries.get(key(manifest.id));
      await pluginClient(client, previous ?? { ...manifest, digest: undefined }).install(candidate);
      pending.current?.abort();
      const { plugins } = await client.plugins();
      update(new Map(plugins.map(item => [key(item.id), item])));
      setCandidate(undefined);
      select(key(manifest.id));
    } catch (reason) {
      setError(reason instanceof Error ? reason.message : 'Installation failed.');
    }
    setBusy(false);
  }

  return { entries, choose: () => input.current?.click(), remove, candidate, input, inspect, error, close, busy, install };
}
