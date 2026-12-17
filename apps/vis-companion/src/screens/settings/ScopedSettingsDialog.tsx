import { useContext, useEffect, useMemo, useRef, useState } from 'react';
import { SearchIcon } from '../../components/icons';
import { onSettingsChanged, type GatewayClient } from '../../lib/gateway';
import type { SettingDecidedIn, SettingValue, SettingsResponse, SettingsTarget, Toggle, ToggleGroup } from '../../lib/types';
import { OpenMachineSettings, OpenScopedSettings } from '../../lib/open-settings';
import { filterSettings, flattenSettings, replaceSetting, settingsSections, settingWriteMessage } from '../../lib/setting-tree';
import { Alert } from '@/components/ui/alert';
import { CloseButton, Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { Text } from '@/components/ui/text';
import { McpServersPanel, SettingRow, settingPreview, settingTree } from './MachineSettings';
import { ExtensionsPanel, SkillSources, splitExtensionSkills, isSkillGroup, hasExtensionNotice, isExtensionGroup, type SettingHead } from './ExtensionSettings';
import { SettingMachine } from './SettingField';
import { hostOf } from '../../lib/endpoints';
import { onWake } from '../../lib/wake';
import { ScopedSettingsShell } from './ScopedSettingsShell';
import { SettingsBandsOpen, SettingsLoading, SettingsPanel } from './SettingsLayout';

type ScopedSettingsProps = {
  client: GatewayClient;
  target: SettingsTarget;
  onClose: () => void;
};

/** A new owner gets new form and request state, never a previous owner's catalog. */
export function ScopedSettingsDialog(props: ScopedSettingsProps) {
  return <ScopedSettingsContent key={`${props.target.scope}:${props.target.target_id ?? ''}`} {...props} />;
}

function ScopedSettingsContent({ client, target, onClose }: ScopedSettingsProps) {
  const { scope, target_id } = target;
  const owner = useMemo(() => ({ scope, target_id }), [scope, target_id]);
  const machineHost = hostOf(client.base);
  const settingMachine = useMemo(() => ({ client, label: machineHost }), [client, machineHost]);
  const [data, setData] = useState<SettingsResponse | null>(() => client.cachedSettings(owner));
  const [pending, setPending] = useState<{ id: string; preview?: boolean | string } | null>(null);
  const [error, setError] = useState<string | null>(null);
  const [search, setSearch] = useState('');
  const searchInput = useRef<HTMLInputElement>(null);
  const epoch = useRef(0);
  const openMachine = useContext(OpenMachineSettings);
  const openScoped = useContext(OpenScopedSettings);
  const saving = useRef(false);
  useEffect(() => {
    const controller = new AbortController();
    let reading = false;
    const refresh = async () => {
      if (reading || saving.current) return;
      reading = true;
      const version = epoch.current;
      try {
        const next = await client.settings(controller.signal, owner);
        if (!controller.signal.aborted) {
          if (version === epoch.current) {
            setData(next);
            // A slow gateway that answers again ends the failure it reported.
            setError(null);
          }
        }
      } catch (err) {
        if (!controller.signal.aborted && version === epoch.current) setError((err as Error).message);
      }
      reading = false;
    };
    // No timer: only this dialog or another client changes these settings, and a
    // 3 s poll cost 27 statements a read, also while the app was hidden. Read on
    // open, on wake and on a change from another client; a save reads its own answer.
    void refresh();
    const offWake = onWake(() => void refresh());
    const offChanged = onSettingsChanged(client.base, () => void refresh());
    return () => { controller.abort(); offWake(); offChanged(); };
  }, [client, owner]);
  const save = async (toggle: Toggle, action: 'toggle' | 'value' | 'inherit', value?: SettingValue) => {
    if (saving.current) return false;
    saving.current = true;
    epoch.current += 1;
    setPending({ id: toggle.id, preview: settingPreview(toggle, action, value) });
    setError(null);
    return (async () => {
      try {
        const saved = await client.setSetting(toggle.id, action, value, owner);
        setData((current) => current && ({
          ...current,
          groups: current.groups.map((group) => ({ ...group, toggles: replaceSetting(group.toggles, saved) })),
        }));
        // Keep the acknowledged row if a follow-up read of dependent settings fails.
        void reread({ background: true });
        if (saved.change_error) setError(saved.change_error);
        return true;
      } catch (err) {
        setError(settingWriteMessage((err as Error).message, toggle, value));
        return false;
      }
    })().finally(() => {
      saving.current = false;
      setPending(null);
    });
  };
  // An explicit refresh replaces the catalog; a poll that started earlier must not.
  const reread = async ({ background = false } = {}) => {
    const version = ++epoch.current;
    if (!background) setError(null);
    try {
      const next = await client.settings(undefined, owner);
      if (version === epoch.current) setData(next);
    } catch (err) {
      if (version !== epoch.current) return;
      if (!background) throw err;
      const message = (err as Error).message;
      setError((current) => current ?? message);
    }
  };
  const retry = async () => {
    try { await reread(); } catch (err) { setError((err as Error).message); }
  };
  const needle = search.toLowerCase().trim();
  const bandsOpen = useContext(SettingsBandsOpen);
  const groups = splitExtensionSkills(settingsSections(data?.groups ?? []))
    .map((group) => ({
      ...group,
      toggles: group.title.toLowerCase().includes(needle) || (isSkillGroup(group) && 'skills'.includes(needle))
        ? group.toggles
        : filterSettings(group.toggles, (toggle) =>
            `${toggle.label} ${toggle.description ?? ''}`.toLowerCase().includes(needle),
          ),
    }))
    // A failed extension keeps its section, with its error, even without settings.
    .filter((group) =>
      group.toggles.length || (hasExtensionNotice(group) && group.title.toLowerCase().includes(needle)),
    );
  const matches = groups.reduce((count, group) => count + flattenSettings(group.toggles).length, 0);
  const extensions = groups.filter(isExtensionGroup);
  const skills = groups.filter(isSkillGroup);
  // A locked inherited row opens the settings that decide it, in place of this dialog (#373).
  const canOpen = (where: SettingDecidedIn) =>
    where.scope === 'global' ? Boolean(openMachine) : Boolean(openScoped && where.target_id);
  const openSettings = (where: SettingDecidedIn) => {
    onClose();
    if (where.scope === 'global') openMachine?.(client.base);
    else openScoped?.(client, { scope: where.scope, target_id: where.target_id, label: where.label });
  };
  const row = (toggle: Toggle, head?: SettingHead) => settingTree(toggle, (setting) => (
    <SettingRow key={setting.id} toggle={setting} head={setting === toggle ? head : undefined} busy={pending !== null}
      preview={pending?.id === setting.id ? pending.preview : undefined}
      onToggle={() => void save(setting, 'toggle')} onPick={(value) => save(setting, 'value', value)} onInherit={() => void save(setting, 'inherit')}
      onRemove={() => save(setting, 'inherit')}
      onOpenSettings={setting.decided_in && canOpen(setting.decided_in) ? openSettings : undefined} />
  ));
  const rows = (group: ToggleGroup) => group.toggles.length > 0 && (
    <div className="divide-y divide-edge">{group.toggles.map((toggle) => row(toggle))}</div>
  );
  const clearSearch = () => {
    setSearch('');
    searchInput.current?.focus();
  };

  return (
    <SettingMachine.Provider value={settingMachine}>
      <ScopedSettingsShell target={target} catalogLabel={data?.label} onClose={onClose}>
        <div className="min-h-0 overflow-y-auto">
          <div className="sticky top-0 z-10 border-b border-edge-strong bg-panel-2 px-3 py-3 sm:px-4">
            <Input
              ref={searchInput}
              type="search"
              icon={<SearchIcon className="size-4" />}
              action={search && (
                <CloseButton aria-label="Clear settings search" onClick={clearSearch} />
              )}
              aria-label="Search settings"
              placeholder="Search settings"
              value={search}
              onChange={(event) => setSearch(event.target.value)}
              onKeyDown={(event) => {
                if (event.key === 'Escape' && search) {
                  event.preventDefault();
                  event.stopPropagation();
                  clearSearch();
                }
              }}
            />
            {data && needle && matches > 0 && (
              <Text as="p" variant="meta" role="status" className="mt-2">
                {matches} {matches === 1 ? 'match' : 'matches'}
              </Text>
            )}
          </div>
          {error && (
            <div className="space-y-3 p-3">
              <Alert variant="destructive">{error}</Alert>
              {!data && <Button variant="meta-picker" onClick={() => void retry()}>Retry</Button>}
            </div>
          )}
          {/* Until the first catalog arrives, nothing below it stands half built. */}
          {!data && !error && <SettingsLoading />}
          {data && needle && groups.length === 0 && (
            <div className="flex flex-col items-center gap-2 px-4 py-4 text-center">
              <Text as="p" role="status" variant="description" className="[overflow-wrap:anywhere]">
                No settings match “{search.trim()}”
              </Text>
              <Button variant="meta-picker" onClick={clearSearch}>Clear search</Button>
            </div>
          )}
          {data && (groups.length > 0 || !needle) && (
            // A search opens every band again, so a folded band cannot hide a match.
            <SettingsBandsOpen.Provider value={bandsOpen || Boolean(needle)}>
            {/* `divide-y` rules only between bands, so the last band gets its own rule and does not look open. */}
            <div className="divide-y divide-edge [&>:last-child]:border-b [&>:last-child]:border-edge">
              {groups.filter((group) => !isExtensionGroup(group) && !isSkillGroup(group)).map((group) => <SettingsPanel key={needle ? `${group.id}:search` : group.id} title={group.title} headingLevel={3}>
                {rows(group)}
              </SettingsPanel>)}
              <SkillSources groups={skills} rows={rows} searching={Boolean(needle)} headingLevel={3} />
              {!needle && <McpServersPanel client={client} target={owner} />}
              {(!needle || extensions.length > 0) && <ExtensionsPanel client={client} target={owner} groups={extensions} hasActions={!needle}
                onRefresh={reread} renderSetting={row} />}
            </div>
            </SettingsBandsOpen.Provider>
          )}
        </div>
      </ScopedSettingsShell>
    </SettingMachine.Provider>
  );
}
