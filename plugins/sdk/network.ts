import type { PluginNetworkRule } from '../../apps/vis-companion/src/lib/wire.generated.ts';

function endpoint(url: string) {
  if (url.length > 512 || !url.startsWith('https://')) return false;
  const slash = url.indexOf('/', 8);
  if (slash < 0) return false;
  const host = url.slice(8, slash);
  const path = url.slice(slash);
  const labels = host.split('.');
  return host.length <= 253 && labels.length >= 2 && /^[a-z]+$/.test(labels.at(-1)!)
    && labels.every(label => /^[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?$/.test(label))
    && !/[^a-zA-Z0-9._~/-]/.test(path) && !path.split('/').some(part => part === '.' || part === '..');
}

/** A server action can call one fixed endpoint. Only the gateway can grant it. */
export function validNetwork(value: unknown, actions: readonly string[]): value is PluginNetworkRule[] {
  const unique = new Set<string>();
  if (!Array.isArray(value) || value.length > 64) return false;
  for (const rule of value) {
    if (!rule || typeof rule !== 'object' || Array.isArray(rule)
      || Object.keys(rule).some(key => !['action', 'method', 'url', 'bearer'].includes(key))
      || !actions.includes(rule.action) || rule.action === 'read' || unique.has(rule.action)
      || (rule.method !== 'GET' && rule.method !== 'POST')
      || typeof rule.url !== 'string' || !endpoint(rule.url)
      || ('bearer' in rule && typeof rule.bearer !== 'boolean')) return false;
    unique.add(rule.action);
  }
  return true;
}
