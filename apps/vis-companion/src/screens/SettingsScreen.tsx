import { type ReactNode, useCallback, useContext, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';

import type { GatewayConn, SpeechPrefs, ThemePref, Toggle, ToggleGroup } from '../lib/types';
import { GatewayClient } from '../lib/gateway';
import { useBrand } from '../lib/brand';
import { paintAppearance, paintThemePref } from '../lib/theme';
import {
  DEFAULT_SPEECH_PREFS,
  getSpeechPrefs,
  getThemePref,
  loadAppearance,
  saveAppearance,
  watchAppearance,
  setThemePref,
  watchThemePref,
} from '../lib/storage';
import { speechOutput } from '../lib/speech';
import {
  AppsIcon,
  ChevronIcon,
  FileTreeIcon,
  LogIcon,
  MinusIcon,
  PlusIcon,
  ProjectsIcon,
  RefreshIcon,
  SettingsIcon,
  StarIcon,
  ThinkingIcon,
  AddressIcon,
} from '../components/icons';
import { AUTO_THEME_PREF } from '../lib/themes.generated';
import { Alert } from '@/components/ui/alert';
import { DialogContent, Dialog } from '@/components/ui/dialog';
import { Button } from '@/components/ui/button';
import { SettingsSearch } from '@/components/ui/settings-search';
import { cn } from '@/lib/utils';
import { AppearanceRows, GeneralRow } from './settings/AppearanceRows';
import { appearanceMatches } from '../lib/appearance';
import { Switch } from '@/components/ui/switch';
import { Text } from '@/components/ui/text';
import { AddMachine, MachineRows, useFleetHealth } from '../components/Machines';
import { ThisComputer } from '../components/ThisComputer';
import {
  ENGINE_VERBS,
  connectEngine,
  isLocalPaired,
  useLocalEngine,
} from '../lib/local-engine';
import { DiagnosticsPanel } from './settings/DiagnosticsPanel';
import { MachineSettings, machineSections, searchMachine, type MachineSection } from './settings/MachineSettings';
import { machineLabel } from '../lib/fleet';
import { SettingsBandsOpen, SettingsCards } from './settings/SettingsLayout';

/** One page of the settings screen: this device's own, the paired machines, or a machine section. */
type Page = 'app:general' | 'app:diagnostics' | 'machines' | MachineSection;

/** A machine's identity across an address change: a URL is a property of it, not it. */
/** Icon for one settings page in the section list. */
function pageIcon(id: Page) {
  if (id.startsWith('group:')) return FileTreeIcon;
  const icons: Partial<Record<Page, typeof SettingsIcon>> = {
    general: SettingsIcon,
    engines: ThinkingIcon,
    models: StarIcon,
    skills: ProjectsIcon,
    mcp: AddressIcon,
    extensions: AppsIcon,
    machines: AddressIcon,
    'app:general': SettingsIcon,
    'app:diagnostics': LogIcon,
  };
  return icons[id] ?? SettingsIcon;
}

function machineId(conn: GatewayConn): string {
  return conn.id ?? conn.url;
}

/**
 * SETTINGS IS ONE PLACE: this device on the left, the machines on the right.
 *
 * There used to be two settings dialogs that could never be open at once —
 * `Application settings` behind the cog in the bar, `Machine settings` behind a
 * machine's `⋯` three screens away — so "where do I change this?" was answered by
 * remembering which of two doors a choice lived behind, and pairing a machine was
 * filed under the device while the machine it produced was filed somewhere else.
 *
 * One dialog, two columns, one rule between them. MACHINES owns the fleet — which
 * machines this device is paired with, how to add another, and what each of them
 * decides — and APPLICATION owns what this copy of Vis decides (its theme).
 * Machines leads, because the cog is opened to reach a machine far more often than to
 * repaint the app, and below `sm:` the columns stack in that same order.
 *
 * A sole online machine stays fully open, with no disclosure control. With several
 * machines, each row opens its own settings independently. Unavailable rows retry
 * the connection instead of disclosing settings.
 */
export function SettingsDialog({
  gateways,
  primaryUrl,
  providerMachineUrl,
  providerId,
  machineUrl,
  startOnMachines = false,
  recovery,
  notice,
  onDismissNotice,
  onAddMachine,
  onMakePrimary,
  onRename,
  onRemove,
  onSelectAddress,
  onClose,
  contextSession,
}: {
  gateways: GatewayConn[];
  primaryUrl?: string | null;
  /** Open this machine immediately; Providers is the first panel under its row. */
  providerMachineUrl?: string;
  /** Focus this provider's row in the Providers panel of `providerMachineUrl` (#406). */
  providerId?: string;
  /** Open this machine immediately, for example from a locked inherited setting (#373). */
  machineUrl?: string;
  /** Pairing is setup, and setup happens HERE — never by leaving this dialog. */
  onAddMachine: (conn: GatewayConn, makeActive?: boolean) => Promise<void>;
  /**
   * A machine's own verbs act on the ROW they came out of, and every one of them
   * names its machine. They used to act on whichever machine the column happened
   * to be READING, because they were controls in that machine's own panel — so a
   * fleet's verbs all pointed at one row, and the row under the thumb was not it.
   */
  onMakePrimary?: (conn: GatewayConn) => void | Promise<void>;
  onRename?: (conn: GatewayConn, label: string | undefined) => void | Promise<void>;
  onRemove?: (conn: GatewayConn) => void | Promise<void>;
  /**
   * Bind one machine to a different address. It acts on the ROW it came out of —
   * the machine's own address line — and never on another machine's.
   */
  onSelectAddress?: (conn: GatewayConn, url: string, pinned: boolean) => void | Promise<void>;
  startOnMachines?: boolean;
  recovery?: { url?: string; onRecovered: () => void };
  notice?: string | null;
  onDismissNotice?: () => void;
  onClose?: () => void;
  /** The session open behind this dialog: its machine locks the rows that session's own scopes decide. */
  contextSession?: { url: string; sid: string };
}) {
  const local = useLocalEngine();
  const [appearance, setAppearance] = useState(loadAppearance);
  const [pref, setPref] = useState<ThemePref>(AUTO_THEME_PREF);
  // A white label with a theme has one palette, so there is nothing to choose.
  const hasBrandTheme = useBrand().theme !== undefined;
  const [speechPrefs, setSpeechPrefs] = useState<SpeechPrefs>(DEFAULT_SPEECH_PREFS);
  const [pending, setPending] = useState<string | null>(null);
  const [err, setErr] = useState<string | null>(null);
  const [isAdding, setIsAdding] = useState(startOnMachines && gateways.length === 0);
  const addRef = useRef<HTMLDivElement | null>(null);
  // One search for both columns: the application rows and each machine's own settings.
  const [search, setSearch] = useState('');
  const searchInput = useRef<HTMLInputElement>(null);
  const needle = search.toLowerCase().trim();
  const bandsOpen = useContext(SettingsBandsOpen);
  const hit = (...texts: string[]) => !needle || texts.join(' ').toLowerCase().includes(needle);
  const clearSearch = () => {
    setSearch('');
    searchInput.current?.focus();
  };
  const clearSearchText = () => setSearch('');

  // The form opens at the TOP of a column that scrolls itself, so a fleet already
  // scrolled past its first rows would otherwise answer the ＋ off-screen.
  useEffect(() => {
    if (isAdding) addRef.current?.scrollIntoView({ block: 'nearest', behavior: 'auto' });
  }, [isAdding]);

  useEffect(() => {
    let cancelled = false;
    void (async () => {
      const [theme, speech] = await Promise.all([getThemePref(), getSpeechPrefs()]);
      if (cancelled) return;
      setPref(theme);
      setSpeechPrefs(speech);
    })();
    return () => {
      cancelled = true;
    };
  }, []);

  // A choice in another tab: `main.tsx` paints it, and this marks it as the current one.
  useEffect(() => watchThemePref(setPref), []);
  useEffect(() => watchAppearance(setAppearance), []);

  useEffect(() => {
    const handleKeyDown = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      // One Escape, one surface: the pairing form closes first, or adding a machine
      // and reading its settings ended on the same keystroke.
      if (isAdding) {
        setIsAdding(false);
        return;
      }
      onClose?.();
    };
    window.addEventListener('keydown', handleKeyDown);
    return () => window.removeEventListener('keydown', handleKeyDown);
  }, [isAdding, onClose]);

  async function chooseTheme(next: ThemePref) {
    setPending(`theme:${next}`);
    try {
      await setThemePref(next);
      setPref(next);
      paintThemePref(next);
    } catch (e) {
      setErr((e as Error).message);
    }
    setPending(null);
  }

  async function changeSpeech(write: () => Promise<void>): Promise<SpeechPrefs> {
    await write();
    const next = await getSpeechPrefs();
    speechOutput.apply(next);
    setSpeechPrefs(next);
    return next;
  }

  // Fleets start closed; MachineRows keeps a sole online machine open automatically.
  // A route from the model picker opens the requested machine directly on Providers.
  const [openIds, setOpenIds] = useState<ReadonlySet<string>>(
    () =>
      new Set(
        gateways
          .filter((conn) => conn.url === providerMachineUrl || conn.url.replace(/\/+$/, '') === machineUrl)
          .map((conn) => machineId(conn)),
      ),
  );
  const toggleMachine = useCallback((conn: GatewayConn) => {
    setOpenIds((open) => {
      const next = new Set(open);
      if (!next.delete(machineId(conn))) next.add(machineId(conn));
      return next;
    });
  }, []);
  // A search opens every machine, so a closed row cannot hide a match.
  const openUrls = new Set(
    gateways.filter((conn) => needle || openIds.has(machineId(conn))).map((conn) => conn.url),
  );

  // ONE SECTION AT A TIME. A route names its machine and section; else the machine
  // the app talks to opens on its General page. On a phone the list shows first.
  const [selectedId, setSelectedId] = useState<string | undefined>(() => {
    const routed = gateways.find((conn) => conn.url === providerMachineUrl || conn.url.replace(/\/+$/, '') === machineUrl)
      ?? gateways.find((conn) => conn.url === primaryUrl)
      ?? gateways[0];
    return routed && machineId(routed);
  });
  const selected = gateways.find((conn) => machineId(conn) === selectedId) ?? gateways[0];
  // Opening a machine in the list never changes the page beside it.
  const [expandedId, setExpandedId] = useState(providerMachineUrl || machineUrl ? selectedId : undefined);
  const expanded = gateways.find((conn) => machineId(conn) === expandedId);
  const [page, setPage] = useState<Page>(() =>
    startOnMachines ? 'machines' : providerMachineUrl ? 'models' : gateways.length > 0 ? 'general' : 'app:general');
  const [isPageShown, setIsPageShown] = useState(Boolean(startOnMachines || providerMachineUrl || machineUrl));
  useEffect(() => {
    // Handle the shortcut before the session search behind this dialog.
    const findSetting = (event: KeyboardEvent) => {
      if (event.key !== '/' || event.metaKey || event.ctrlKey || event.altKey || event.defaultPrevented) return;
      if (event.target instanceof Element && event.target.closest('input, textarea, [contenteditable="true"]')) return;
      event.preventDefault();
      const input = searchInput.current;
      if (input?.getClientRects().length) input.focus();
      else {
        setIsPageShown(false);
        requestAnimationFrame(() => searchInput.current?.focus());
      }
    };
    window.addEventListener('keydown', findSetting, true);
    return () => window.removeEventListener('keydown', findSetting, true);
  }, []);

  // Each machine's catalog names its sections; a cached one draws the list at once.
  const [machineGroups, setMachineGroups] = useState<Record<string, readonly ToggleGroup[]>>({});
  const selectedClient = useMemo(() => selected && new GatewayClient(selected), [selected]);
  // No catalog yet, no machine sections: a list that may not exist would mislead.
  const knownGroups = (selected && machineGroups[selected.url]) ?? selectedClient?.cachedSettings()?.groups;
  const sections = knownGroups ? machineSections(knownGroups) : [];

  const expandedClient = useMemo(() => expanded && new GatewayClient(expanded), [expanded]);
  const expandedGroups = expanded && (machineGroups[expanded.url] ?? expandedClient?.cachedSettings()?.groups);
  const [failedUrl, setFailedUrl] = useState<string>();

  // Diagnostics is its own page, so it opens with its facts shown.
  const [diagOpen, setDiagOpen] = useState(true);

  const { health, retry } = useFleetHealth(gateways, recovery);

  // A search hides a machine whose catalog keeps nothing. The dialog reads each online
  // machine's catalog once when a search starts. A machine that has not answered,
  // refused or is offline stays, because nobody knows that it has no match.
  const [catalogs, setCatalogs] = useState<Record<string, readonly ToggleGroup[]>>({});
  const isSearching = needle !== '';
  const onlineConns = gateways.filter((conn) => health[conn.url]?.state === 'online');
  // The parent gives a fresh array on each refresh, so the effect keys on the addresses.
  const onlineRef = useRef(onlineConns);
  useLayoutEffect(() => {
    onlineRef.current = onlineConns;
  }, [onlineConns]);
  const onlineKey = onlineConns.map((conn) => conn.url).join('\n');
  const contextUrl = contextSession?.url;
  const contextSid = contextSession?.sid;
  const expandedUrl = expanded?.url;
  const expandedHealth = expandedUrl ? health[expandedUrl]?.state : undefined;
  const catalogFailed = failedUrl !== undefined && failedUrl === expandedUrl;
  useEffect(() => {
    if (!expandedClient || !expandedUrl || expandedGroups || expandedHealth !== 'online' || isSearching || catalogFailed) return;
    const ctrl = new AbortController();
    expandedClient.settings(ctrl.signal, undefined, expandedUrl === contextUrl ? contextSid : undefined)
      .then(({ groups }) => {
        if (!ctrl.signal.aborted) setMachineGroups((known) => ({ ...known, [expandedUrl]: groups ?? [] }));
      })
      .catch(() => {
        if (!ctrl.signal.aborted) setFailedUrl(expandedUrl);
      });
    return () => ctrl.abort();
  }, [expandedClient, expandedUrl, expandedGroups, expandedHealth, isSearching, catalogFailed, contextUrl, contextSid]);

  useEffect(() => {
    if (!isSearching || onlineKey === '') return;
    const ctrl = new AbortController();
    for (const conn of onlineRef.current) {
      new GatewayClient(conn)
        .settings(ctrl.signal, undefined, conn.url === contextUrl ? contextSid : undefined)
        .then((settings) => setCatalogs((known) => ({ ...known, [conn.url]: settings.groups ?? [] })))
        // The machine stays shown, and its own panel reports the failure.
        .catch((e: unknown) => {
          if (!ctrl.signal.aborted) console.warn('settings search: catalog read failed', conn.url, e);
        });
    }
    return () => ctrl.abort();
  }, [isSearching, onlineKey, contextUrl, contextSid]);
  const isWithoutMatch = (conn: GatewayConn) =>
    isSearching &&
    health[conn.url]?.state === 'online' &&
    catalogs[conn.url] !== undefined &&
    searchMachine(catalogs[conn.url], search).isEmpty;
  const hiddenMachines = gateways.filter(isWithoutMatch);
  const shownMachines = gateways.filter((conn) => !isWithoutMatch(conn));

  // Keep the cached switch interactive while the primary machine refreshes it.
  const thinkingRead = useRef<AbortController | null>(null);
  const thinkingConn = gateways.find((conn) => conn.url === primaryUrl) ?? gateways[0];
  const thinkingHealth = thinkingConn && health[thinkingConn.url]?.state;
  const thinkingClient = useMemo(() => thinkingConn && new GatewayClient(thinkingConn), [thinkingConn]);
  const cachedModes = useMemo(() => thinkingClient?.cachedSetting('simplified_thinking_modes'), [thinkingClient]);
  const [confirmed, setConfirmed] = useState<{ client: GatewayClient; row: Toggle | null }>();
  const [thinkingBusy, setThinkingBusy] = useState(false);
  const current = confirmed?.client === thinkingClient ? confirmed : undefined;
  const thinkingModes = current ? current.row : cachedModes;
  useEffect(() => {
    if (!thinkingClient || thinkingHealth !== 'online') return;
    const ctrl = new AbortController();
    thinkingRead.current = ctrl;
    const finish = (row: Toggle | null) => {
      if (!ctrl.signal.aborted) setConfirmed({ client: thinkingClient, row });
    };
    thinkingClient.setting('simplified_thinking_modes', ctrl.signal)
      .then((row) => finish(row.type === 'boolean' ? row : null))
      .catch(() => finish(null));
    return () => ctrl.abort();
  }, [thinkingClient, thinkingHealth]);

  async function toggleThinkingModes(enabled: boolean) {
    if (!thinkingClient || !thinkingModes || thinkingBusy) return;
    thinkingRead.current?.abort();
    setThinkingBusy(true);
    try {
      const row = await thinkingClient.setSetting(thinkingModes.id, 'value', enabled);
      setConfirmed({ client: thinkingClient, row });
    } catch (e) {
      setErr((e as Error).message);
    }
    setThinkingBusy(false);
  }

  // The application rows, as data: the search reads the same name and description that a row shows.
  const appRows: { label: string; description?: string; control: ReactNode }[] = [
    ...(thinkingClient && thinkingHealth !== 'offline' && current?.row !== null
      ? [
          {
            label: thinkingModes?.label ?? 'Simplified thinking modes',
            description: thinkingModes?.description ??
              'Offer quick, balanced and deep. Off offers every thinking level of the model.',
            control: thinkingModes ? (
              <Switch
                label={thinkingModes.label}
                checked={thinkingModes.enabled === true}
                isBusy={thinkingBusy}
                disabled={thinkingBusy}
                onCheckedChange={(enabled) => void toggleThinkingModes(enabled)}
              />
            ) : (
              <span aria-hidden className="h-5 w-9 shrink-0 bg-panel-2" />
            ),
          },
        ]
      : []),
  ].filter((row) => hit(row.label, row.description ?? ''));
  const isEngineShown = hit('Vis on this computer', 'update');
  const shown = appearanceMatches(needle, hasBrandTheme);
  const hasAppearance = shown.theme || shown.font || shown.accent;
  const isDiagnosticsShown = hit('Diagnostics');
  const isAppEmpty =
    Boolean(needle) &&
    !(local.engine && isEngineShown) &&
    appRows.length === 0 &&
    !hasAppearance &&
    !isDiagnosticsShown;

  const sectionTitle = (id: Page) =>
    id === 'app:general' ? 'General'
        : id === 'app:diagnostics' ? 'Diagnostics'
          : id === 'machines' ? 'Machines'
            : sections.find((section) => section.id === id)?.title ?? 'General';
  const choose = (next: Page) => {
    setPage(next);
    setIsPageShown(true);
  };
  const navItem = (id: Page, label = sectionTitle(id), machine?: GatewayConn) => {
    const Icon = pageIcon(id);
    return (
      <Button
        key={id}
        variant="plain"
        nativeClick
        aria-current={page === id && !needle && (!machine || machine === selected) ? 'page' : undefined}
        onClick={() => {
          clearSearchText();
          if (machine) setSelectedId(machineId(machine));
          choose(id);
        }}
        className="flex min-h-9 w-full min-w-0 items-center gap-3 px-3 text-left text-ui text-dialog-hint transition-colors duration-150 hover:text-foreground focus-visible:underline focus-visible:outline-none aria-[current=page]:font-bold aria-[current=page]:text-foreground"
      >
        <Icon className="size-4 shrink-0" />
        <span className="truncate">{label}</span>
      </Button>
    );
  };
  const machineNav = (conn: GatewayConn) => {
    const id = machineId(conn);
    const open = expandedId === id;
    const label = machineLabel(conn);
    return (
      <div key={id}>
        <Button
          variant="plain"
          nativeClick
          aria-expanded={open}
          onClick={() => {
            setFailedUrl(undefined);
            setExpandedId(open ? undefined : id);
          }}
          className="flex min-h-9 w-full min-w-0 items-center gap-3 px-3 text-left text-ui text-dialog-hint hover:text-foreground focus-visible:underline focus-visible:outline-none aria-expanded:text-foreground"
        >
          <AddressIcon className="size-4 shrink-0" />
          <span className="min-w-0 flex-1 truncate">{label}</span>
          <ChevronIcon open={open} className="size-3.5 shrink-0" />
        </Button>
        {open && (
          <div className="pl-5">
            {expandedHealth === 'offline' || expandedHealth === 'auth' || catalogFailed ? (
              <div className="flex min-h-9 items-center justify-between px-3">
                <Text variant="meta">{expandedHealth === 'auth' ? 'Token required' : expandedHealth === 'offline' ? 'Offline' : 'Settings unavailable'}</Text>
                <Button size="icon" variant="ghost" aria-label={`Retry settings for ${label}`}
                  onClick={() => {
                    setFailedUrl(undefined);
                    if (expandedHealth !== 'online') void retry(conn);
                  }}>
                  <RefreshIcon className="size-4" />
                </Button>
              </div>
            ) : expandedGroups ? (
              machineSections(expandedGroups).map((section) => navItem(section.id, section.title, conn))
            ) : (
              <Text as="p" variant="meta" role="status" className="flex min-h-9 items-center px-3">Loading settings…</Text>
            )}
          </div>
        )}
      </div>
    );
  };
  const navGroup = (title: string, children: ReactNode, action?: ReactNode) => (
    <div role="group" aria-label={title} className="px-2 pb-2">
      <div className="flex min-h-9 items-center gap-2 px-3">
        <Text as="h3" variant="group" className="min-w-0 flex-1 truncate text-dialog-hint">{title}</Text>
        {action}
      </div>
      {children}
    </div>
  );

  const appGeneral = (
    <>
      {err && (
        <div className="p-3 sm:p-4">
          <Alert variant="destructive">{err}</Alert>
        </div>
      )}
      {isAppEmpty && (
        <Text as="p" role="status" variant="description" className="px-3 py-4 text-center [overflow-wrap:anywhere] sm:px-4">
          No application settings match “{search.trim()}”.
        </Text>
      )}
      {hasAppearance && (
        <AppearanceRows
          show={shown}
          theme={pref}
          busy={pending !== null}
          value={appearance}
          onTheme={chooseTheme}
          onChange={(next) => {
            setAppearance(next);
            paintAppearance(next);
            void saveAppearance(next).catch((error: Error) => setErr(error.message));
          }}
        />
      )}
      <div className="min-w-0 bg-panel empty:hidden">
        {/* Only the desktop app has this state: Vis on this computer and its update. */}
        {local.engine && isEngineShown && (
          <div className="px-3 py-3 sm:px-4">
            <ThisComputer
              engine={local.engine}
              isChecking={local.isChecking}
              isCheckFailed={local.isCheckFailed}
              {...ENGINE_VERBS}
              onConnect={
                local.isGatewayOpen && !isLocalPaired(gateways, local.gatewayId)
                  ? connectEngine
                  : undefined
              }
            />
          </div>
        )}
        {appRows.map((row) => (
          <GeneralRow key={row.label} label={row.label} hint={row.description}>
            {row.control}
          </GeneralRow>
        ))}
      </div>
    </>
  );
  const appDiagnostics = isDiagnosticsShown && (
    <DiagnosticsPanel isOpen={diagOpen} onToggle={() => setDiagOpen((open) => !open)} />
  );
  const machineSettings = (conn: GatewayConn, only?: MachineSection) => (
    <MachineSettings
      key={machineId(conn)}
      gateway={conn}
      only={only}
      speechPrefs={speechPrefs}
      onSpeechChange={changeSpeech}
      onGroups={(groups) => setMachineGroups((known) => ({ ...known, [conn.url]: groups }))}
      contextSessionId={contextSession?.url === conn.url ? contextSession.sid : undefined}
      isProvidersOpen={conn.url === providerMachineUrl}
      focusProviderId={conn.url === providerMachineUrl ? providerId : undefined}
      search={search}
    />
  );
  // PAIRING OPENS ON THE MACHINES PAGE, never as a second dialog over this one.
  const machinesList = (renderPanel?: (conn: GatewayConn) => ReactNode) => (
    <>
      {startOnMachines && !needle && local.engine && !isLocalPaired(gateways, local.gatewayId) && (
        <div className="px-3 py-3 sm:px-4">
          <ThisComputer engine={local.engine} isUpdateShown={false} {...ENGINE_VERBS}
            onConnect={local.isGatewayOpen ? connectEngine : undefined} />
        </div>
      )}
      {isAdding && (
        <div ref={addRef} className="space-y-3 p-3 sm:p-4">
          <Text as="h3" variant="label">Add a machine</Text>
          <AddMachine
            onAdd={async (conn, makeActive) => {
              await onAddMachine(conn, makeActive);
              setIsAdding(false);
            }}
          />
        </div>
      )}
      {gateways.length > 0 ? (
        <MachineRows
          conns={shownMachines}
          alignMenuWithHeader
          showSettings={!renderPanel}
          openUrls={openUrls}
          primaryUrl={primaryUrl}
          health={health}
          onPick={renderPanel ? toggleMachine : (conn) => {
            setExpandedId(machineId(conn));
            setSelectedId(machineId(conn));
            choose('general');
          }}
          onRetry={retry}
          onMakePrimary={onMakePrimary}
          onRename={onRename}
          onForget={onRemove}
          onSelectAddress={onSelectAddress}
          renderPanel={renderPanel}
        />
      ) : !isAdding && (
        <Text as="p" variant="description" className="px-4 py-4 text-center">
          No paired machines.
        </Text>
      )}
      {hiddenMachines.length > 0 && (
        <Text as="p" role="status" variant="meta" className="border-t border-edge px-3 py-3 sm:px-4">
          Hidden without matches: {hiddenMachines.map(machineLabel).join(', ')}
        </Text>
      )}
    </>
  );
  const addInHeader = isPageShown && page === 'machines' && !needle;
  const addMachineButton = (
    <Button
      size="icon"
      variant="ghost"
      aria-label={isAdding ? 'Cancel adding a machine' : 'Add a machine'}
      aria-expanded={isAdding}
      onClick={() => {
        setIsAdding((open) => !open);
        clearSearchText();
        choose('machines');
      }}
    >
      {isAdding ? <MinusIcon className="size-4" /> : <PlusIcon className="size-4" />}
    </Button>
  );

  // A search shows every match at once: the machines with their open settings, then
  // this device's own rows. Without one, the page holds one section.
  const content = needle ? (
    <SettingsBandsOpen.Provider key="search" value>
      <div className="space-y-2">
        {machinesList((conn) => machineSettings(conn))}
        {appGeneral}
        {appDiagnostics}
      </div>
    </SettingsBandsOpen.Provider>
  ) : (
    <SettingsBandsOpen.Provider key={page} value={bandsOpen || page !== 'machines'}>
     <SettingsCards.Provider value={page !== 'machines'}>
      {page === 'app:general' ? appGeneral
          : page === 'app:diagnostics' ? appDiagnostics
            : page === 'machines' ? machinesList()
              // A machine that has not answered shows its row, with its retry, not an empty page.
              : selected && health[selected.url]?.state === 'online' ? machineSettings(selected, page)
                : machinesList()}
     </SettingsCards.Provider>
    </SettingsBandsOpen.Provider>
  );

  return (
    // The app's ONE dialog component, as a screen over the whole window: sections on
    // the left, one section on the right. On a phone the list and the section take
    // turns, and the band's back returns to the list.
    <Dialog variant="screen" onOpenChange={() => onClose?.()}>
      <DialogContent
        title="Settings"
        className="settings-view border-0"
        onClose={onClose}
        band={(
          <span className="flex min-w-0 items-center gap-1">
            {isPageShown && !needle && (
              <Button size="icon" variant="ghost" className="sm:hidden" aria-label="All settings" onClick={() => setIsPageShown(false)}>
                <ChevronIcon back className="size-4" />
              </Button>
            )}
            <Text as="p" variant="label" className="truncate">
              <span className="text-dialog-hint">
                {`Settings / ${!needle && selected && !page.startsWith('app:') && page !== 'machines' ? `${machineLabel(selected)} / ` : ''}`}
              </span>
              {needle ? 'Search' : sectionTitle(page)}
            </Text>
            {addInHeader && <span className="ml-auto px-3">{addMachineButton}</span>}
          </span>
        )}
      >
        {notice && (
          <Alert variant="destructive" dismiss={onDismissNotice ? { label: 'Dismiss', onClick: onDismissNotice } : undefined}>
            {notice}
          </Alert>
        )}
        <div className="flex min-h-0 flex-1 flex-col sm:flex-row">
          <nav
            aria-label="Settings sections"
            className={cn(
              'flex min-h-0 w-full shrink-0 flex-col overflow-y-auto overscroll-contain bg-panel-2 sm:w-72',
              isPageShown && !needle && 'hidden sm:flex',
              needle && 'shrink-0 sm:flex-1 sm:shrink-0 sm:flex-none',
            )}
          >
            <div className="sticky top-0 z-10 bg-panel-2 px-5 pt-1">
              <SettingsSearch inputRef={searchInput} value={search} onChange={setSearch} onClear={clearSearch} shortcut />
            </div>
            {!needle && (
              <>
                {navGroup('Machines', gateways.map(machineNav), (
                  <div className="flex items-center gap-5">
                    {gateways.length > 0 && (
                      <Button size="icon" variant="ghost" aria-label="Manage machines" title="Manage machines"
                        onClick={() => {
                          setIsAdding(false);
                          choose('machines');
                        }}>
                        <SettingsIcon className="size-4" />
                      </Button>
                    )}
                    {!addInHeader && addMachineButton}
                  </div>
                ))}
                {navGroup('Application', (
                  <>
                    {navItem('app:general')}
                    {navItem('app:diagnostics')}
                  </>
                ))}
              </>
            )}
          </nav>
          <main
            aria-label={needle ? 'Search results' : sectionTitle(page)}
            className={cn(
              'min-h-0 min-w-0 flex-1 overflow-y-auto overscroll-contain',
              !isPageShown && !needle && 'hidden sm:block',
            )}
          >
            <div className="mx-auto w-full max-w-4xl sm:px-4 sm:pt-1">{content}</div>
          </main>
        </div>
      </DialogContent>
    </Dialog>
  );
}
