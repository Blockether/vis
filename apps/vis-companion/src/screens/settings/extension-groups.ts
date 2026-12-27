import type { SettingGroup } from '../../lib/types';
import type { Setting } from '../../lib/wire.generated';

export function isSkillGroup(group: SettingGroup): boolean {
  return group.id.startsWith('skills:');
}

/** Extension sections stand under Extensions. Older gateways do not mark them. */
export function isExtensionGroup(group: SettingGroup): boolean {
  return Boolean(group.extension);
}

/** Give packaged skills their own source before filtering settings by search. */
export function splitExtensionSkills(groups: SettingGroup[]): SettingGroup[] {
  const sources: SettingGroup[] = [];
  const sections = groups.map((group) => {
    if (!isExtensionGroup(group)) return group;
    const skills = group.toggles.filter(isSkillToggle);
    if (!skills.length) return group;
    sources.push({
      id: `skills:${group.id}`,
      title: group.title,
      toggles: skills.map((toggle) => ({ ...toggle, label: memberLabel(group, toggle.label) })),
    });
    return { ...group, toggles: group.toggles.filter((toggle) => !isSkillToggle(toggle)) };
  });
  return [...sections, ...sources];
}

/** A skill that the extension packages. The gateway gives its row a `skills_` id. */
function isSkillToggle(toggle: Setting): boolean {
  return toggle.id.startsWith('skills_');
}

/** A packaged skill repeats its extension's name, for example `vis-spel/browser` under `vis-spel`. */
export function memberLabel(group: SettingGroup, label: string): string {
  const prefix = `${group.title}/`;
  return label.startsWith(prefix) && label.length > prefix.length ? label.slice(prefix.length) : label;
}
