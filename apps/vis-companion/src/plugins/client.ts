import { validNetwork } from '../../../../plugins/sdk/network';
import type { GatewayClient } from '../lib/gateway';
import type { JsonValue, PluginCommand, PluginManifest, PluginPackage } from '../lib/wire.generated';
import type { PluginCall } from './sdk/symbol';
import { parsePluginCall } from './symbols';

export type PluginState = { revision: number } & { [key: string]: JsonValue };
export type PluginAction = NonNullable<PluginCommand['action']>;
export type Review = { kind: 'review'; text: string; destination: 'copy' | 'x' };
export type FrameMessage = Review | { kind: 'ready' } | { kind: 'dispatch'; id: number; action: PluginAction };
export type HostMessage =
  | { kind: 'render'; state: PluginState; busy: boolean; theme: Record<string, string>; palette?: string; style?: string }
  | { kind: 'result'; id: number; error?: string };

// This is an early file-picker check. The gateway validates all package limits before storing it.
export function isPluginPackage(value: unknown): value is PluginPackage {
  if (!value || typeof value !== 'object' ||
    !('backend' in value) || typeof value.backend !== 'string' ||
    ('worker' in value && typeof value.worker !== 'string') ||
    !('web' in value) || typeof value.web !== 'string' ||
    !('manifest' in value)) return false;
  const meta = value.manifest;
  return !!meta && typeof meta === 'object' &&
    !('grants' in meta) &&
    'id' in meta && typeof meta.id === 'string' &&
    'title' in meta && typeof meta.title === 'string' &&
    'description' in meta && typeof meta.description === 'string' &&
    'icon' in meta && typeof meta.icon === 'string' &&
    'version' in meta && typeof meta.version === 'string' &&
    'surfaces' in meta && Array.isArray(meta.surfaces) && meta.surfaces.every(item => typeof item === 'string') &&
    'actions' in meta && Array.isArray(meta.actions) && meta.actions.every(item =>
      item && typeof item === 'object' && typeof item.kind === 'string' && typeof item.description === 'string' &&
      Array.isArray(item.params) && item.params.every((param: unknown) => typeof param === 'string')) &&
    (!('network' in meta) || validNetwork(meta.network, meta.actions.map(item => item.kind)));
}

function isState(value: JsonValue): value is PluginState {
  return value !== null && typeof value === 'object' && !Array.isArray(value) &&
    typeof value.revision === 'number' && Number.isSafeInteger(value.revision) && value.revision >= 0;
}

export function pluginClient(client: GatewayClient, manifest: PluginManifest) {
  function send(command: Omit<PluginCommand, 'id'>, signal?: AbortSignal) {
    return client.plugin({ id: manifest.id, digest: manifest.digest, ...command }, signal);
  }
  async function stateFor(command: Omit<PluginCommand, 'id'>, signal?: AbortSignal) {
    const { installed, state } = await send(command, signal);
    if (!installed) return null;
    if (!isState(state)) throw new Error('Invalid app state from gateway.');
    return state;
  }
  return {
    read: (signal?: AbortSignal) => stateFor({ operation: 'read' }, signal),
    install: async (pkg: PluginPackage) => { await send({ operation: 'install', package: pkg }); },
    enable: async () => { await send({ operation: 'enable' }); },
    disable: async () => { await send({ operation: 'disable' }); },
    permissions: async (grants: string[]) => { await send({ operation: 'permissions', grants }); },
    uninstall: async () => { await send({ operation: 'uninstall' }); },
    dispatch: (revision: number, action: PluginAction) => stateFor({ operation: 'dispatch', revision, action }),
    worker: (sid: string, action: PluginAction, signal: AbortSignal) => send({ operation: 'worker', sid, action }, signal),
  };
}

export async function workerCall(
  client: GatewayClient, sid: string, manifest: PluginManifest, call: PluginCall, signal: AbortSignal,
  onState?: (state: PluginState) => void,
) {
  const reply = await pluginClient(client, manifest).worker(sid, parsePluginCall(manifest, call), signal);
  if (!reply.installed) throw new Error('Install this app first.');
  if (reply.result !== undefined) return reply.result;
  if (!isState(reply.state)) throw new Error('Invalid app state from gateway.');
  if (!signal.aborted) onState?.(reply.state);
  return reply.state;
}
