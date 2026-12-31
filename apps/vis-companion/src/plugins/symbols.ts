import type { ClientExtensions, PluginManifest } from '../lib/wire.generated';
import { argumentsFor, symbol, type PluginCall } from './sdk/symbol';

export function pluginExtensions({ id, description, actions }: PluginManifest): ClientExtensions {
  return { extensions: [{
    name: id, alias: id, description,
    symbols: actions.map(({ kind, params, description }) =>
      symbol(id + '.' + kind, params, kind === 'read' ? 'observation' : 'mutation',
        params.length ? description + ' Pass all arguments as strings, including numeric IDs and versions.' : description)),
  }] };
}

export function parsePluginCall({ id, actions }: PluginManifest, call: PluginCall) {
  const operation = actions.find(item => call.name === id + '.' + item.kind);
  if (!operation || operation.params.includes('kind')) throw new Error('Invalid plugin call.');
  const args = argumentsFor(call, operation.params);
  for (const [name, value] of Object.entries(args)) {
    if (typeof value !== 'string') throw new Error(call.name + ' expects ' + name + ' as a string. Quote numeric values.');
  }
  return { ...args, kind: operation.kind };
}
