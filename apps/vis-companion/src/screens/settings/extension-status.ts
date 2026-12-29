import type { SettingsProjectExtensions, SettingGroup } from '../../lib/types';
import type { ExtensionReload, Setting } from '../../lib/wire.generated';

/** Where an extension is installed. Built-in extensions ship with Vis and need no scope. */
export function extensionScope(group: SettingGroup): 'project' | 'global' | undefined {
  const origin = group.extension?.origin;
  return origin === 'project' || origin === 'global' ? origin : undefined;
}

/** An error keeps its section visible, even when it has no settings. */
export function hasExtensionNotice({ extension }: SettingGroup): boolean {
  return Boolean(extension && (extension.status !== 'loaded' || extension.error));
}

/** A reload report: a short summary that stays visible, and details that a reader opens. */
export interface ExtensionReloadReport {
  summary: string[];
  details: string[];
}

/**
 * The reload report. The summary counts each scanned scope and keeps failures visible. A machine
 * reload counts the project extensions, which reload only in Project settings. The directories and
 * extension names are details. Issues #348, #373 and #411.
 */
export function extensionReloadStatus(
  result: ExtensionReload,
  global: boolean,
  project?: SettingsProjectExtensions,
): ExtensionReloadReport {
  const scopes = result.scopes ?? [];
  const summary: string[] = [];
  const details: string[] = [];
  if (!scopes.length) summary.push(`${result.loaded} loaded, ${result.failed} failed.`);
  for (const entry of scopes) {
    const label = entry.scope === 'project' ? 'project extensions' : 'machine extensions';
    const title = label.charAt(0).toUpperCase() + label.slice(1);
    const failed = entry.failed > 0 ? `, ${entry.failed} failed` : '';
    summary.push(entry.loaded + entry.failed === 0 ? `No ${label}.` : `${title}: ${entry.loaded} loaded${failed}.`);
    const names = entry.extensions.length ? entry.extensions.join(', ') : 'none';
    details.push(`${title} in ${entry.dirs.join(', ')}: ${names}.`);
  }
  if (global && project) {
    const noun = project.count === 1 ? 'project extension reloads' : 'project extensions reload';
    summary.push(`${project.count} ${noun} in Project settings.`);
    if (project.names.length) details.push(`Project extensions of ${project.label}: ${project.names.join(', ')}.`);
  } else if (global) {
    summary.push('Project extensions reload in Project settings.');
  }
  if (result.failed > 0) summary.push('Each failed extension shows its error.');
  return { summary, details };
}

/** The Auto/On/Off choice of an optional tool extension. The gateway names it after the extension. */
export function isEngineToggle(toggle: Setting): boolean {
  return toggle.id.startsWith('engines_');
}
