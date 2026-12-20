import { memberLabel } from './extension-groups';
import { useContext, useId, useState, type ReactNode } from 'react';
import { RefreshIcon } from '../../components/icons';
import { Alert } from '@/components/ui/alert';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import { Button } from '@/components/ui/button';
import { Tabs } from '@/components/ui/tabs';
import { Text } from '@/components/ui/text';
import { CompactText } from '@/components/ui/text-context';
import { GatewayError, type GatewayClient } from '../../lib/gateway';
import { OpenScopedSettings } from '../../lib/open-settings';
import type {
  ExtensionReload,
  SettingsProjectExtensions,
  SettingsTarget,
  Toggle,
  ToggleGroup,
} from '../../lib/types';
import { SettingsNested, SettingsPanel, SettingsSection } from './SettingsLayout';

export function SkillSources({ groups, rows, searching, headingLevel = 4 }: {
  groups: ToggleGroup[];
  rows: (group: ToggleGroup) => ReactNode;
  searching: boolean;
  headingLevel?: 3 | 4;
}) {
  const [selected, setSelected] = useState<string>();
  const active = groups.find((group) => group.id === selected) ?? groups[0];
  if (!active) return null;
  const choices = groups.map(({ id, title, toggles }) => ({ id, label: `${title} (${toggles.length})` }));
  return (
    <SettingsSection key={String(searching)} title="Skills" headingLevel={headingLevel} defaultOpen={searching || undefined}>
      <Tabs label="Skills" choices={choices} selected={active.id} onSelect={setSelected}
        className="space-y-0" bar={{ className: 'flex min-h-(--layout-row) items-stretch bg-panel-2' }}>
        {rows(active)}
      </Tabs>
    </SettingsSection>
  );
}

/** Where an extension is installed. Built-in extensions ship with Vis and need no scope. */
export function extensionScope(group: ToggleGroup): 'project' | 'global' | undefined {
  const origin = group.extension?.origin;
  return origin === 'project' || origin === 'global' ? origin : undefined;
}

/** A failed load keeps its section visible, even when it has no settings. */
export function hasExtensionNotice(group: ToggleGroup): boolean {
  return Boolean(group.extension && group.extension.status !== 'loaded');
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

/** The load error of one extension section, or nothing while it loads normally. */
export function ExtensionNotice({ group }: { group: ToggleGroup }) {
  const extension = group.extension;
  if (!extension || !hasExtensionNotice(group)) return null;
  const stale = extension.status === 'stale';
  return (
    <div className="px-(--layout-gutter) py-(--layout-section)">
      {extension.status !== 'loaded' && (
        <Alert variant={stale ? 'warning' : 'destructive'}>
          {stale ? 'Reload failed. Vis uses the last loaded version.' : 'Extension failed to load.'}
          {extension.error ? ` ${extension.error}` : ''}
        </Alert>
      )}
    </div>
  );
}

/**
 * The row that names an extension: its label is the heading, with the install scope beside it.
 * The extension's Auto/On/Off choice is this row, so the name shows once.
 */
export interface SettingHead {
  id: string;
  level: 4 | 5 | 6;
  scope?: 'project' | 'global';
}

/** The Auto/On/Off choice of an optional tool extension. The gateway names it after the extension. */
export function isEngineToggle(toggle: Toggle): boolean {
  return toggle.id.startsWith('engines_');
}

function ExtensionGroup({
  group,
  headingLevel,
  renderSetting,
}: {
  group: ToggleGroup;
  headingLevel: 4 | 5 | 6;
  renderSetting: (toggle: Toggle, head?: SettingHead) => ReactNode;
}) {
  const headingId = useId();
  const scope = extensionScope(group);
  const engine = group.toggles.find(isEngineToggle);
  const members = group.toggles.filter((toggle) => toggle !== engine);
  const memberRow = (toggle: Toggle) => renderSetting({ ...toggle, label: memberLabel(group, toggle.label) });
  return (
    <section aria-labelledby={headingId} className="min-w-0">
      {engine ? (
        renderSetting(engine, { id: headingId, level: headingLevel, scope })
      ) : (
        <div className="flex min-w-0 items-baseline gap-(--layout-md) px-(--layout-gutter) py-(--layout-sm)">
          <Text
            as={headingLevel === 4 ? 'h4' : headingLevel === 5 ? 'h5' : 'h6'}
            id={headingId}
            variant="heading"
            className="min-w-0 flex-auto truncate"
          >
            {group.title}
          </Text>
          {scope && <Text variant="meta">{scope}</Text>}
        </div>
      )}
      <ExtensionNotice group={group} />
      {members.length > 0 && (
        <CompactText.Provider value>
          <div className="ps-(--layout-md) sm:ps-(--layout-lg)">
            {members.map(memberRow)}
          </div>
        </CompactText.Provider>
      )}
    </section>
  );
}

function actionError(error: unknown): string {
  const type = error instanceof GatewayError && error.status === 404
    ? (error.body as { error?: { type?: unknown } } | undefined)?.error?.type
    : undefined;
  return type === 'not-found'
    ? 'This gateway does not support extension reload. Update Vis on that machine.'
    : (error as Error).message;
}

function ReloadDetails({ details, open, onToggle }: {
  details: ExtensionReloadReport['details'];
  open: boolean;
  onToggle: () => void;
}) {
  if (!details.length) return null;
  return (
    <>
      <CollapsibleTrigger className="mt-(--layout-xs)" open={open} onClick={onToggle}>
        Details
      </CollapsibleTrigger>
      <CollapsibleContent open={open} className="settings-expanded">
        <ul className="space-y-(--layout-xs)">
          {details.map((line) => (
            <li key={line}>
              <Text as="span" variant="description" className="break-words">{line}</Text>
            </li>
          ))}
        </ul>
      </CollapsibleContent>
    </>
  );
}

/**
 * Every extension section stands under one Extensions heading. Its reload button runs trusted
 * extension code where these settings apply, then reads the settings catalog again.
 */
export function ExtensionsPanel({
  client,
  target,
  groups,
  hasActions = true,
  projectExtensions,
  onRefresh,
  renderSetting,
}: {
  client: GatewayClient;
  target?: SettingsTarget;
  /** Extension sections in catalog order. */
  groups: ToggleGroup[];
  /** A search shows only the matching sections, without the reload button. */
  hasActions?: boolean;
  /** Machine settings only: the project extensions of the open session. */
  projectExtensions?: SettingsProjectExtensions;
  onRefresh: () => Promise<unknown>;
  /** One setting row; the dialog that saves it draws it. `head` marks the row that names its extension. */
  renderSetting: (toggle: Toggle, head?: SettingHead) => ReactNode;
}) {
  const [busy, setBusy] = useState(false);
  const [status, setStatus] = useState<ExtensionReloadReport | null>(null);
  const [isDetailsOpen, setDetailsOpen] = useState(false);
  // Only a finished machine reload report points to Project settings.
  const [isReported, setReported] = useState(false);
  const scope = target?.scope ?? 'global';
  const scoped = scope !== 'global';
  const headingLevel = scoped ? 3 : 4;
  // Inside a section band the Extensions heading is one level lower, and so are its extensions.
  const isNested = useContext(SettingsNested);
  const groupLevel = ((isNested ? headingLevel + 1 : headingLevel) + 1) as 4 | 5 | 6;
  const openScoped = useContext(OpenScopedSettings);
  const project = scoped ? undefined : projectExtensions;
  const openProject = project && openScoped
    ? () => openScoped(client, { scope: 'project', target_id: project.target_id, label: project.label })
    : undefined;
  const reload = async () => {
    setBusy(true);
    setStatus({ summary: ['Reloading…'], details: [] });
    setReported(false);
    setDetailsOpen(false);
    try {
      const result = await client.reloadExtensions(target);
      await onRefresh();
      setStatus(extensionReloadStatus(result, !scoped, project));
      setReported(true);
    } catch (error) {
      setStatus({ summary: [actionError(error)], details: [] });
    }
    setBusy(false);
  };

  return (
    <SettingsPanel
      title="Extensions"
      headingLevel={headingLevel}
      action={
        hasActions ? (
          <Button
            size="icon"
            variant="ghost"
            aria-label="Reload extensions"
            disabled={busy}
            onClick={() => void reload()}
          >
            <RefreshIcon isBusy={busy} className="size-4" />
          </Button>
        ) : undefined
      }
    >
      {/* The reload report stands below the header as a left-aligned note (#373): a short
          summary, then its directories and names as folded details (#411). */}
      {hasActions && status && (
        <div role="status" className="px-(--layout-gutter) py-(--layout-sm) text-left">
          <Text as="p" variant="description" className="break-words">{status.summary.join(' ')}</Text>
          <ReloadDetails details={status.details} open={isDetailsOpen} onToggle={() => setDetailsOpen((open) => !open)} />
          {isReported && openProject && (
            <Button variant="outline" size="panel" className="mt-(--layout-xs)" onClick={openProject}>Open Project settings</Button>
          )}
        </div>
      )}
      {hasActions && groups.length === 0 && (
        <div className="px-(--layout-gutter) py-(--layout-sm) text-left">
          <Text as="p" variant="description">
            No extension settings for this {scoped ? scope : 'machine'}.
          </Text>
        </div>
      )}
      {groups.map((group) => (
        <ExtensionGroup
          key={group.id}
          group={group}
          headingLevel={groupLevel}
          renderSetting={renderSetting}
        />
      ))}
    </SettingsPanel>
  );
}
