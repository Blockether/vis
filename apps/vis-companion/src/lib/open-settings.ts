import type { PluginKind } from './workspace';
import { createContext } from 'react';
import type { GatewayClient } from './gateway';
import type { SettingLevel } from './wire.generated';

/** Opens Machine settings of the gateway at `base`. Locked inherited rows use it (#373). */
export const OpenMachineSettings = createContext<((base: string) => void) | undefined>(undefined);

/** Opens Project, Group or Session settings over the current settings (#373). */
export const OpenScopedSettings = createContext<
  ((client: GatewayClient, target: SettingLevel) => void) | undefined
>(undefined);

/** Opens Browser preferences on this device over the current session. */
export const OpenBrowserSettings = createContext<(() => void) | undefined>(undefined);

/** One mount point for opening a plugin in the active session of this gateway. */
export type PluginTarget = { client: GatewayClient; open: (tab: PluginKind) => void };
export const PluginNavigation = createContext<{
  bind: (target: PluginTarget) => () => void;
  manage: () => void;
} | undefined>(undefined);
