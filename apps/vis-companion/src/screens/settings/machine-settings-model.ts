import { createElement, Fragment, type ReactNode } from 'react';
import { filterSettings, settingsSections } from '../../lib/setting-tree';
import type { SettingsScope, Toggle, ToggleGroup } from '../../lib/types';
import { matchesEngineModel } from './engine-model-search';
import { isExtensionGroup, isSkillGroup, splitExtensionSkills } from './extension-groups';

/** The settings dialog name of a scope: global settings are Machine settings. */
export function scopeTitle(scope: SettingsScope): string {
  if (scope === 'group') return 'Private Space';
  return scope === 'global' ? 'Machine' : `${scope.charAt(0).toUpperCase()}${scope.slice(1)}`;
}

/**
 * Why this row is read-only here, or null: the tooltip of its `(locked)` mark. A wider scope decides an inherited extension
 * setting (#373). A more specific scope can also decide the row for the open session:
 * changing it here would not change what that session uses.
 */
export function lockNote(toggle: Toggle): string | null {
  if (toggle.lock_reason) return toggle.lock_reason;
  if (toggle.decided_in) {
    return `Set in ${scopeTitle(toggle.decided_in.scope)} settings. You cannot change it per ${toggle.scope === 'group' ? 'Private Space' : toggle.scope ?? 'scope'}.`;
  }
  // A restricted boolean denies with false, a restricted enum with its first choice.
  const denied = toggle.type === 'enum' ? toggle.value === toggle.choices?.[0] : toggle.enabled === false;
  if (toggle.inheritance === 'restrict' && denied && toggle.source
      && toggle.source !== 'default' && toggle.source !== toggle.scope) {
    return `${scopeTitle(toggle.source)} settings deny this permission. This scope cannot allow it.`;
  }
  const by = toggle.overridden_by;
  if (!by) return null;
  const where = `${scopeTitle(by.scope)} settings`;
  const effect =
    by.enabled !== undefined
      ? `turn this ${by.enabled ? 'on' : 'off'}`
      : (toggle.type === 'enum' || toggle.type === 'number') && by.value !== undefined
        ? `set this to ${String(by.value)}`
        : 'set this';
  return `${where} ${effect} for this session. Change it in ${where}.`;
}

/**
 * One setting row and the rows under it, at any depth. Each level stands one step in.
 * A boolean parent that is off shows no rows under it: they cannot act until it is on.
 */
export function settingTree(toggle: Toggle, render: (toggle: Toggle) => ReactNode): ReactNode {
  const children = toggle.type === 'boolean' && toggle.enabled === false ? [] : toggle.children ?? [];
  return createElement(
    Fragment,
    { key: toggle.id },
    render(toggle),
    children.length > 0 && createElement(
      'div',
      { className: 'settings-expanded ps-(--layout-md) sm:ps-(--layout-lg)' },
      children.map((child) => settingTree(child, render)),
    ),
  );
}

export const MODELS_TITLE = 'Models';

export const behaviorLabels: Record<string, string> = {
  provider_fallback: 'Provider fallback',
  vision_fallback_describe: 'Image descriptions',
  refusal_fallback: 'Refusal fallback',
};

export function routingLabel(row: Toggle) {
  if (row.id === 'model_routing') return 'Agents';
  if (row.id === 'subagent_models') return 'Subagents';
  return row.label;
}

/**
 * What a search keeps of one machine's catalog. The machine's panel draws from it, and the
 * settings dialog hides a machine whose search keeps nothing.
 */
export function searchMachine(groups: readonly ToggleGroup[], search: string) {
  const needle = search.toLowerCase().trim();
  const hit = (...texts: string[]) => !needle || texts.join(' ').toLowerCase().includes(needle);
  // A search keeps the rows that match by name or description, and a whole group that matches by title.
  const sections = splitExtensionSkills(settingsSections(groups));
  const modelRows = sections.find((group) => group.id === 'providers')?.toggles.filter((row) =>
    row.editor === 'models' && hit(MODELS_TITLE, 'Routing', routingLabel(row), row.label),
  ) ?? [];
  const catalog = sections.map((group) => group.id === 'providers'
    ? { ...group, toggles: group.toggles.filter((row) => row.editor !== 'models') }
    : group);
  const soundRows = catalog
    .filter((group) => group.id === 'general' || group.id === 'sounds')
    .flatMap((group) => group.toggles)
    .filter((row) => row.id === 'sounds' || row.id === 'sound_presets');
  const sounds = hit('Notifications') ? soundRows : filterSettings(soundRows, (row) => hit(row.label, row.description ?? ''));
  const speechRows = catalog.flatMap((group) => group.toggles)
    .filter((row) => row.id === 'speech_model_memory' || row.id === 'speech_preload_model');
  const showSpeechGroup = hit('Engines') || hit('Speech engines', 'Speech to text', 'Text to speech', 'voice', 'ASR', 'TTS');
  const speechOptions = showSpeechGroup || hit('Resources') ? speechRows :
    filterSettings(speechRows, (row) => hit(row.label, voiceLabel(row), row.description ?? ''));
  // The timeout ID carries the model ref, so search can keep a machine before reading residency.
  const idlePrefix = 'engine_idle_';
  const engineModelMatches = (row: Toggle) => row.id.startsWith(idlePrefix) &&
    matchesEngineModel(row.id.slice(idlePrefix.length), needle);
  const engineGroup = catalog.find((group) => group.id === 'engines');
  const speechSet = new Set(speechRows);
  const soundSet = new Set(soundRows);
  const engineOptions = engineGroup?.toggles.filter((row) => !speechSet.has(row)) ?? [];
  const engineRows = hit('Engines') || hit('Idle timeout per model', 'Resources') ? engineOptions :
    filterSettings(engineOptions, (row) => hit(row.label, row.description ?? '', row.id) || engineModelMatches(row));
  const showDecisionGroup = hit('Engines') || hit('Decision models', 'System One', 'SystemOne');
  const isDecisionShown = showDecisionGroup || engineOptions.some(engineModelMatches);
  const decisionSearch = showDecisionGroup ? '' : needle;
  const shown = catalog
    .map((group) => {
      const rows = group.toggles.filter((row) => !soundSet.has(row) && !speechSet.has(row));
      const toggles = (group.id === 'providers' ? hit(MODELS_TITLE, 'Behavior') : hit(group.title)) || (isSkillGroup(group) && hit('Skills'))
        ? rows
        : filterSettings(rows, (toggle) => hit(toggle.label, behaviorLabels[toggle.id] ?? '', toggle.description ?? ''));
      return { ...group, toggles };
    })
    .filter((group) => !needle || group.toggles.length > 0);
  // The gateway names the sections. This machine adds its own panels to the section with the same id.
  const section = (id: string) => shown.find((group) => group.id === id);
  const general = section('general');
  const providers = section('providers');
  // Older gateways still send Voice as its own section; its rows stand in General.
  const voice = section('voice');
  const skills = shown.filter(isSkillGroup);
  const sectionIds = ['general', 'engines', 'providers', 'voice'];
  // Panels without setting rows stand in a search only when their own name matches.
  const extensions = (hit('Extensions') ? sections : shown).filter(isExtensionGroup);
  const isNotificationsShown = hit('Notifications') || sounds.length > 0;
  const isSpeechShown = showSpeechGroup;
  const isGenerationShown = hit(
    'Engines', 'Generation models', 'GGUF', 'multimodal', 'llama.cpp', 'libmtmd',
    'MLX', 'safetensors', 'Metal', 'CUDA', 'CPU', 'backends',
  );
  const isEnginesShown = isSpeechShown || speechOptions.length > 0 || isGenerationShown || isDecisionShown || engineRows.length > 0;
  const isProvidersShown = hit(MODELS_TITLE, 'Providers') || Boolean(providers?.toggles.length) || modelRows.length > 0;
  const isMcpShown = hit('MCP servers');
  const generalRows = general?.toggles.filter((toggle) => !toggle.is_experimental) ?? [];
  const experimentalRows = general?.toggles.filter((toggle) => toggle.is_experimental) ?? [];
  const isGeneralShown =
    generalRows.length > 0 || experimentalRows.length > 0 || Boolean(voice) || isNotificationsShown;
  const otherGroups = shown.filter(
    (group) => group.toggles.length > 0 && !isExtensionGroup(group) && !isSkillGroup(group) && !sectionIds.includes(group.id),
  );
  const isEmpty =
    Boolean(needle) && !isGeneralShown && !isEnginesShown && !isProvidersShown && otherGroups.length === 0 && !skills.length && !isMcpShown && !extensions.length;
  return {
    needle, general, providers, modelRows, voice, skills, extensions, otherGroups, generalRows, experimentalRows,
    sounds, isNotificationsShown, isSpeechShown, isProvidersShown, isMcpShown,
    isGeneralShown, isEmpty, speechOptions, engineRows, isEnginesShown, isDecisionShown, isGenerationShown, decisionSearch,
  };
}

export function voiceLabel(row: Toggle) {
  return row.id === 'speech_model_memory' ? 'Voice memory limit' : 'Preload voice model';
}
