import { createContext } from 'react';
import type { GatewayClient } from '../../lib/gateway';
import type { Toggle } from '../../lib/types';

/** The editors whose own legend shows the setting's label and description, so the row adds none. */
export const ownsLegend = (setting: Toggle) =>
  setting.editor === 'list' || setting.editor === 'tools' || setting.editor === 'paths'
  || setting.editor === 'filesystem' || setting.editor === 'network';

/** The machine whose settings these are, so a folder field can browse its disk. */
export const SettingMachine = createContext<{ client: GatewayClient; label: string } | null>(null);

/** The state that a row shows beside its label, with the reason as the tooltip. */
export const SettingState = createContext<{ word: 'locked' | 'inherited'; reason: string } | null>(null);
