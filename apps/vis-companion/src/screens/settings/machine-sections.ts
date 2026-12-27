import type { SettingGroup } from '../../lib/types';
import { searchMachine } from './machine-settings-model';
import { type MachineSection } from './MachineSettings';

/** The pages of one machine, in order, from its catalog. Unknown catalogs list the fixed ones. */
export function machineSections(groups: readonly SettingGroup[] | null): { id: MachineSection; title: string }[] {
  const found = groups ? searchMachine(groups, '') : null;
  return [
    { id: 'general', title: found?.general?.title ?? 'General' },
    ...(!found || found.isEnginesShown ? [{ id: 'engines' as const, title: 'Engines' }] : []),
    { id: 'models', title: 'Models' },
    ...(found?.otherGroups ?? []).map((group) => ({ id: `group:${group.id}` as const, title: group.title })),
    ...(found?.skills.length ? [{ id: 'skills' as const, title: 'Skills' }] : []),
    { id: 'mcp', title: 'MCP servers' },
    ...(found?.extensions.length ? [{ id: 'extensions' as const, title: 'Extensions' }] : []),
  ];
}
