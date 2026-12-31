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
    !('web' in value) || typeof value.web !== 'string' ||
    !('manifest' in value)) return false;
  const meta = value.manifest;
  return !!meta && typeof meta === 'object' &&
    'id' in meta && typeof meta.id === 'string' &&
    'title' in meta && typeof meta.title === 'string' &&
    'description' in meta && typeof meta.description === 'string' &&
    'icon' in meta && typeof meta.icon === 'string' &&
    'version' in meta && typeof meta.version === 'string' &&
    'surfaces' in meta && Array.isArray(meta.surfaces) && meta.surfaces.every(item => typeof item === 'string') &&
    'actions' in meta && Array.isArray(meta.actions) && meta.actions.every(item =>
      item && typeof item === 'object' && typeof item.kind === 'string' && typeof item.description === 'string' &&
      Array.isArray(item.params) && item.params.every((param: unknown) => typeof param === 'string'));
}

function isState(value: JsonValue): value is PluginState {
  return value !== null && typeof value === 'object' && !Array.isArray(value) &&
    typeof value.revision === 'number' && Number.isSafeInteger(value.revision) && value.revision >= 0;
}

export function pluginClient(client: GatewayClient, manifest: PluginManifest) {
  async function send(command: Omit<PluginCommand, 'id'>, signal?: AbortSignal) {
    const { installed, state } = await client.plugin({ id: manifest.id, digest: manifest.digest, ...command }, signal);
    if (!installed) return null;
    if (!isState(state)) throw new Error('Invalid app state from gateway.');
    return state;
  }
  return {
    read: (signal?: AbortSignal) => send({ operation: 'read' }, signal),
    install: (pkg: PluginPackage) => send({ operation: 'install', package: pkg }),
    uninstall: () => send({ operation: 'uninstall' }),
    dispatch: (revision: number, action: PluginAction) => send({ operation: 'dispatch', revision, action }),
    worker: (action: PluginAction, signal: AbortSignal) => send({ operation: 'worker', action }, signal),
  };
}

export async function workerCall(client: GatewayClient, manifest: PluginManifest, call: PluginCall, signal: AbortSignal) {
  const state = await pluginClient(client, manifest).worker(parsePluginCall(manifest, call), signal);
  if (!state) throw new Error('Install this app first.');
  return state;
}
