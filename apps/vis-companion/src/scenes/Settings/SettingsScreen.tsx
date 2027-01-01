import { useSaveStatus } from '@/lib/ui/use-save-status';
import { type ReactNode, type RefObject, useEffect, useEffectEvent, useLayoutEffect, useMemo, useRef, useState } from 'react';

import type { GatewayConn, SpeechPrefs, ThemePref, SettingGroup } from '@/lib/types';
import type { Setting } from '@/lib/wire.generated';
import { GatewayClient } from '@/lib/gateway';
import { normalizeBase } from '@/lib/gateway-base';
import { pinnedGateway } from '@/lib/identity-client';
import { PEOPLE_SETTINGS_HASH } from '@/lib/identity-link';
import { isMemberAt, ROLE } from '@/lib/identity-transport';
import { useBrand } from '@/lib/brand';
import { paintThemePref } from '@/lib/theme';
import {
  DEFAULT_SPEECH_PREFS,
  getSpeechPrefs,
  getThemePref,
  loadThemePrefSync,
  setThemePref,
  watchThemePref,
} from '@/lib/storage';
import { speechOutput } from '@/lib/speech';
import {
  AppsIcon,
  CircleAlertIcon,
  CheckIcon,
  CloseIcon,
  ChevronIcon,
  FileTreeIcon,
  MinusIcon,
  TrashIcon,
  PlusIcon,
  ProjectsIcon,
  RefreshIcon,
  SettingsIcon,
  PinIcon,
  ThinkingIcon,
  AddressIcon,
  McpIcon,
} from '@/components/Icons/Icons';
import { Alert } from '@/components/Alert/Alert';
import { DialogContent, Dialog } from '@/components/Dialog/Dialog';
import { Button } from '@/components/Button/Button';
import { SwipeActions } from '@/components/SwipeActions/SwipeActions';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { cn } from '@/lib/utils';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { AppearanceRows } from './AppearanceRows';
import type { PluginTarget } from '@/lib/open-settings';
import { PluginSettings } from './PluginSettings';
import { BrowserSettings } from './BrowserSettings';
import { browserSettingsMatch } from './browser-rows';
import { appearanceMatches } from '@/lib/appearance';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { AddMachine, MachineIdentity, MachineRows, type ReviewInvitation } from '@/scenes/Machines/Machines';
import { useFleetHealth } from '@/scenes/Machines/fleet-health';
import { ThisComputer } from '@/components/ThisComputer/ThisComputer';
import {
  ENGINE_VERBS,
  connectEngine,
  isLocalPaired,
  useLocalEngine,
} from '@/lib/local-engine';
import { DiagnosticsPanel } from '@/components/DiagnosticsPanel/DiagnosticsPanel';
import { machineSections } from './machine-sections';
import { MachineSettings, type MachineSection } from './MachineSettings';
import { searchMachine } from './machine-settings-model';
import { machineLabel } from '@/lib/fleet';
import { SettingsBandsOpen } from '@/lib/ui/settings-layout-context';
import { ConnectionPanel } from '@/components/ConnectionPanel/ConnectionPanel';
import { SettingsPage } from '@/lib/ui/settings-page';
import { PeopleSettings, type PeopleRole } from './PeopleSettings';

type Page = 'application' | 'browser' | 'plugins' | 'people' | MachineSection;

function isMachinePage(page: Page): page is MachineSection {
  return page !== 'application' && page !== 'people' && page !== 'browser' && page !== 'plugins';
}

/** A machine's identity across an address change: a URL is a property of it, not it. */
/** Icon for one settings page in the section list. */
function pageIcon(id: Page) {
  if (id.startsWith('group:')) return FileTreeIcon;
  const icons: Partial<Record<Page, typeof SettingsIcon>> = {
    general: SettingsIcon,
    engines: ThinkingIcon,
    models: PinIcon,
    skills: ProjectsIcon,
    mcp: McpIcon,
    extensions: AppsIcon,
  };
  return icons[id] ?? SettingsIcon;
}

function machineId(conn: GatewayConn): string {
  return conn.id ?? conn.url;
}

type SettingsDialogProps = {
  gateways: GatewayConn[];
  primaryUrl?: string | null;
  /** Open this machine immediately; Providers is the first panel under its row. */
  providerMachineUrl?: string;
  /** Focus this provider's row in the Providers panel of `providerMachineUrl` (#406). */
  providerId?: string;
  /** Open this machine immediately, for example from a locked inherited setting (#373). */
  machineUrl?: string;
  /** Only a host with a verified invitation channel can accept new members. */
  onInvite?: ReviewInvitation;
  /** Pairing is setup, and setup happens HERE — never by leaving this dialog. */
  onAddMachine: (conn: GatewayConn, makeActive?: boolean) => Promise<void>;
  onRemoveMachine?: (conn: GatewayConn) => Promise<void>;
  onRename?: (conn: GatewayConn, label: string | undefined) => void | Promise<void>;
  /**
   * Bind one machine to a different address. It acts on the ROW it came out of —
   * the machine's own address line — and never on another machine's.
   */
  onSelectAddress?: (conn: GatewayConn, url: string, pinned: boolean) => void | Promise<void>;
  startOnMachines?: boolean;
  startOnBrowser?: boolean;
  startOnPlugins?: boolean;
  pluginSession?: RefObject<PluginTarget | null>;
  recovery?: { url?: string; onRecovered: () => void };
  notice?: string | null;
  onDismissNotice?: () => void;
  onClose?: () => void;
  /** The session open behind this dialog: its machine locks the rows that session's own scopes decide. */
  contextSession?: { url: string; sid: string };
};

function useMachineCatalogs(
  { gateways, recovery, contextSession }: Pick<SettingsDialogProps, 'gateways' | 'recovery' | 'contextSession'>,
  selected: GatewayConn | undefined,
  expanded: GatewayConn | undefined,
  search: string,
  needle: string,
) {
  // Each machine's catalog names its sections; a cached one draws the list at once.
  const [machineGroups, setMachineGroups] = useState<Record<string, readonly SettingGroup[]>>({});
  const selectedClient = useMemo(() => selected && new GatewayClient(selected), [selected]);
  // No catalog yet, no machine sections: a list that may not exist would mislead.
  const knownGroups = (selected && machineGroups[selected.url]) ?? selectedClient?.cachedSettings()?.groups;
  const sections = knownGroups ? machineSections(knownGroups) : [];

  const expandedClient = useMemo(() => expanded && new GatewayClient(expanded), [expanded]);
  const expandedGroups = expanded && (machineGroups[expanded.url] ?? expandedClient?.cachedSettings()?.groups);
  const [retryCount, setRetryCount] = useState(0);
  const [failedUrl, setFailedUrl] = useState<string>();

  const { health, retry } = useFleetHealth(gateways, recovery);

  // A search hides a machine whose catalog keeps nothing. The dialog reads each online
  // machine's catalog once when a search starts. A machine that has not answered,
  // refused or is offline stays, because nobody knows that it has no match.
  const [catalogs, setCatalogs] = useState<Record<string, readonly SettingGroup[]>>({});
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

  return {
    setMachineGroups, sections, expandedGroups, failedUrl, setFailedUrl, retryCount, setRetryCount,
    health, retry, hiddenMachines, shownMachines,
  };
}

function useThinkingPreferences(
  gateways: GatewayConn[],
  primaryUrl: string | null | undefined,
  health: ReturnType<typeof useFleetHealth>['health'],
  hit: (...texts: string[]) => boolean,
  setErr: (message: string) => void,
) {
  // Keep the cached switch interactive while the primary machine refreshes it.
  const thinkingRead = useRef<AbortController | null>(null);
  const thinkingConn = gateways.find((conn) => conn.url === primaryUrl) ?? gateways[0];
  const thinkingHealth = thinkingConn && health[thinkingConn.url]?.state;
  const thinkingClient = useMemo(() => thinkingConn && new GatewayClient(thinkingConn), [thinkingConn]);
  const cachedModes = useMemo(() => thinkingClient?.cachedSetting('simplified_thinking_modes'), [thinkingClient]);
  const [confirmed, setConfirmed] = useState<{ client: GatewayClient; row: Setting | null }>();
  const thinkingSave = useSaveStatus();
  const thinkingBusy = thinkingSave.status === 'saving';
  const current = confirmed?.client === thinkingClient ? confirmed : undefined;
  const thinkingModes = current ? current.row : cachedModes;
  useEffect(() => {
    if (!thinkingClient || thinkingHealth !== 'online') return;
    const ctrl = new AbortController();
    thinkingRead.current = ctrl;
    const finish = (row: Setting | null) => {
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
    await thinkingSave.track(async () => {
      const row = await thinkingClient.setSetting(thinkingModes.id, 'value', enabled);
      setConfirmed({ client: thinkingClient, row });
      if (row.change_error || row.enabled !== enabled) throw new Error(row.change_error || 'Change was not applied.');
    }, (error) => setErr(error.message));
  }

  // The application rows, as data: the search reads the same name and description that a row shows.
  const appRows: { label: string; description?: string; control: ReactNode }[] = [
    ...(thinkingClient && thinkingHealth !== 'offline' && current?.row !== null
      ? [
          {
            label: thinkingModes?.label ?? 'Simplified thinking modes',
            description: thinkingModes?.description ??
              'Offer light, balanced and deep. Off offers every thinking level of the model.',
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
  return { thinkingSave, appRows };
}

/** The saved preferences of this device, kept current with the other tabs. */
function useStoredPreferences() {
  const [pref, setPref] = useState<ThemePref>(loadThemePrefSync);
  const [speechPrefs, setSpeechPrefs] = useState<SpeechPrefs>(DEFAULT_SPEECH_PREFS);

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
  return { pref, setPref, speechPrefs, setSpeechPrefs };
}

const navigationState = 'text-dialog-hint hover:text-foreground focus-visible:underline focus-visible:outline-none aria-[current=page]:emphasis-strong aria-[current=page]:text-foreground';

function useSearchShortcut(searchInput: RefObject<HTMLInputElement | null>, setIsPageShown: (shown: boolean) => void) {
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
  }, [searchInput, setIsPageShown]);
}

function useOpenSection({ gateways, primaryUrl, providerMachineUrl, machineUrl, startOnBrowser, startOnPlugins }: Pick<
  SettingsDialogProps, 'gateways' | 'primaryUrl' | 'providerMachineUrl' | 'machineUrl' | 'startOnBrowser' | 'startOnPlugins'
>) {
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
  const peopleLink = typeof location !== 'undefined' && location.hash === PEOPLE_SETTINGS_HASH;
  const [requestedPage, setPage] = useState<Page>(() =>
    peopleLink ? 'people' : startOnBrowser ? 'browser' : startOnPlugins ? 'plugins' : providerMachineUrl ? 'models' : gateways.length > 0 ? 'general' : 'application');
  const [isPageShown, setIsPageShown] = useState(Boolean(peopleLink || startOnBrowser || startOnPlugins || providerMachineUrl || machineUrl));
  return {
    selected, setSelectedId, expanded, expandedId, setExpandedId,
    requestedPage, setPage, isPageShown, setIsPageShown,
  };
}

function useSettingsDialog({
  gateways,
  primaryUrl,
  providerMachineUrl,
  providerId,
  machineUrl,
  startOnMachines = false,
  startOnBrowser = false,
  startOnPlugins = false,
  pluginSession,
  recovery,
  notice,
  onDismissNotice,
  onAddMachine,
  onRemoveMachine,
  onInvite,
  onRename,
  onSelectAddress,
  onClose,
  contextSession,
}: SettingsDialogProps) {
  const local = useLocalEngine();
  const { pref, setPref, speechPrefs, setSpeechPrefs } = useStoredPreferences();
  // A white label with a theme has one palette, so there is nothing to choose.
  const hasBrandTheme = useBrand().theme !== undefined;
  const themeSave = useSaveStatus();
  const [err, setErr] = useState<string | null>(null);
  const [isAdding, setIsAdding] = useState(startOnMachines && gateways.length === 0);
  const addRef = useRef<HTMLDivElement | null>(null);
  // One search for both columns: the application rows and each machine's own settings.
  const [search, setSearch] = useState('');
  const searchInput = useRef<HTMLInputElement>(null);
  const needle = search.toLowerCase().trim();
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

  const handleKeyDown = useEffectEvent((event: KeyboardEvent) => {
    if (event.key !== 'Escape') return;
    event.preventDefault();
    // One Escape, one surface: the pairing form closes first, or adding a machine
    // and reading its settings ended on the same keystroke.
    if (isAdding) {
      setIsAdding(false);
      return;
    }
    onClose?.();
  });
  useEffect(() => {
    window.addEventListener('keydown', handleKeyDown);
    return () => window.removeEventListener('keydown', handleKeyDown);
  }, []);

  async function chooseTheme(next: ThemePref) {
    await themeSave.track(async () => {
      await setThemePref(next);
      setPref(next);
      paintThemePref(next);
    }, (error) => setErr(error.message));
  }

  async function changeSpeech(write: () => Promise<void>): Promise<SpeechPrefs> {
    await write();
    const next = await getSpeechPrefs();
    speechOutput.apply(next);
    setSpeechPrefs(next);
    return next;
  }

  const {
    selected, setSelectedId, expanded, expandedId, setExpandedId,
    requestedPage, setPage, isPageShown, setIsPageShown,
  } = useOpenSection({ gateways, primaryUrl, providerMachineUrl, machineUrl, startOnBrowser, startOnPlugins });
  useSearchShortcut(searchInput, setIsPageShown);

  const [diagOpen, setDiagOpen] = useState(true);

  const {
    setMachineGroups, sections, expandedGroups, failedUrl, setFailedUrl, retryCount, setRetryCount,
    health, retry, hiddenMachines, shownMachines,
  } = useMachineCatalogs({ gateways, recovery, contextSession }, selected, expanded, search, needle);

  const hasIdentityGateway = typeof location !== 'undefined' && Boolean(pinnedGateway()) &&
    gateways.some(conn => normalizeBase(conn.url) === location.origin);
  const peopleRole: PeopleRole | null = !hasIdentityGateway ? null : isMemberAt(location.origin) ? 'member'
    : localStorage.getItem(ROLE) === 'owner' ? 'owner' : null;
  const hasPeople = peopleRole !== null;
  const peopleFound = hasPeople && hit('People · My profile · My devices · Sharing · Shared projects · Shared Spaces · Collaborators',
    peopleRole === 'owner' ? 'Invite person' : '');
  const offline = selected && health[selected.url]?.state === 'offline' && isMachinePage(requestedPage);
  const available = requestedPage === 'people' ? hasPeople : !isMachinePage(requestedPage) || (selected && !offline);
  const page: Page = available ? requestedPage : 'application';

  const { thinkingSave, appRows } = useThinkingPreferences(gateways, primaryUrl, health, hit, setErr);
  const isEngineShown = hit('Vis on this computer', 'update');
  const hasAppearance = appearanceMatches(needle, hasBrandTheme);
  const isDiagnosticsShown = hit('Diagnostics');
  const isAppFound = Boolean(local.engine && isEngineShown) || appRows.length > 0 || hasAppearance || isDiagnosticsShown;
  const browserFound = Boolean(needle) && browserSettingsMatch(needle);
  const pluginsFound = Boolean(needle) && hit('Plugins', 'Install from file', 'Installed plugins', 'visplugin');
  const isAppEmpty = Boolean(needle) && !isAppFound && !browserFound && !pluginsFound;

  const unavailable = selected && isMachinePage(page) && (failedUrl === selected.url || health[selected.url]?.state === 'auth');
  const sectionTitle = (id: Page) => isMachinePage(id)
    ? sections.find((section) => section.id === id)?.title ?? 'General'
    : { application: 'Application', browser: 'Browser', plugins: 'Plugins', people: 'People' }[id];
  const choose = (next: Page) => {
    setIsAdding(false);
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
        aria-current={!isAdding && page === id && !needle && (!machine || machine === selected) ? 'page' : undefined}
        onClick={() => {
          clearSearchText();
          if (machine) setSelectedId(machineId(machine));
          choose(id);
        }}
        className={cn(
          'rail-list-row w-full min-w-0 text-left transition-colors',
          navigationState,
          !machine
            ? 'project-row-height type-navigation-section emphasis-regular'
            : 'session-row-height type-navigation-detail emphasis-label',
        )}
      >
        {machine && <Icon className="size-(--icon-row) shrink-0" />}
        <span className="truncate">{label}</span>
      </Button>
    );
  };
  const hasIdentity = !unavailable && Boolean(onRename || onSelectAddress);

  return {
    gateways, providerMachineUrl, providerId, startOnMachines, notice, onDismissNotice,
    onAddMachine, onRemoveMachine, onInvite, onRename, onSelectAddress, onClose, contextSession,
    local, pref, speechPrefs, themeSave,
    err, isAdding, setIsAdding, addRef, search, setSearch, searchInput, needle,
    clearSearch, clearSearchText, chooseTheme, changeSpeech, selected, expandedId, setExpandedId,
    page, isPageShown: isPageShown && !offline, setIsPageShown, setMachineGroups, expandedGroups, failedUrl, setFailedUrl,
    diagOpen, setDiagOpen, health, retry, hiddenMachines, shownMachines, thinkingSave, appRows,
    isEngineShown, hasAppearance, isDiagnosticsShown, isAppEmpty, browserFound, pluginsFound, pluginSession, primaryUrl, sectionTitle, navItem,
    hasIdentity, unavailable, retryCount, setRetryCount, hasPeople, peopleFound, peopleRole,
    openMachine(conn: GatewayConn) {
      setSelectedId(machineId(conn));
      choose('general');
    },
    connectInNav: startOnMachines && !needle && !isLocalPaired(gateways, local.gatewayId),
  };
}

type SettingsDialogModel = ReturnType<typeof useSettingsDialog>;

function SettingsNavigation({ model, showPage }: { model: SettingsDialogModel; showPage: boolean }) {
  const {
    gateways, connectInNav, local, isAdding,
    setIsAdding, search, setSearch, searchInput, needle, clearSearch, clearSearchText,
    expandedId, setExpandedId, expandedGroups, failedUrl, health, retry, navItem,
  } = model;
  const [removing, setRemoving] = useState<string>();
  const [busy, setBusy] = useState(false);
  const [removeError, setRemoveError] = useState<string>();
  const machineNav = (conn: GatewayConn) => {
    const id = machineId(conn);
    const label = machineLabel(conn);
    const state = health[conn.url]?.state;
    const checking = health[conn.url]?.retrying;
    const problem = state === 'auth' ? 'Token required' : state === 'offline' ? 'Offline'
      : failedUrl === conn.url ? 'Settings unavailable' : undefined;
    const unavailable = Boolean(problem || checking);
    const open = expandedId === id && !unavailable;
    const row = removing === id ? (
      <>
        <div className="flex project-row-height items-center gap-(--layout-md) px-(--layout-gutter)">
          <span className="min-w-0 flex-1 truncate type-navigation-detail text-err" title={label}>Remove {label}?</span>
          <Button size="icon" variant="cancel" aria-label="Cancel" title="Cancel" disabled={busy}
            onClick={() => setRemoving(undefined)}>
            <CloseIcon className="size-(--icon-action)" />
          </Button>
          <Button size="icon" variant="plain" aria-label="Confirm removal" title="Remove from this device"
            className="text-err" disabled={busy} onClick={async () => {
              setBusy(true);
              try {
                await model.onRemoveMachine?.(conn);
                setRemoving(undefined);
              } catch (error) {
                setRemoveError((error as Error).message);
              }
              setBusy(false);
            }}>
            <CheckIcon className="size-(--icon-action)" />
          </Button>
        </div>
        {removeError && <p role="alert">{removeError}</p>}
      </>
    ) : (
      <SwipeActions label={label} compactMenu="visible" actions={model.onRemoveMachine && !busy ? [{
        key: 'remove',
        label: 'Remove',
        name: 'Remove machine',
        tone: 'danger',
        icon: <TrashIcon className="size-(--icon-row)" />,
        onSelect: () => {
          setRemoveError(undefined);
          setRemoving(id);
        },
      }] : []}>
        <div className="flex project-row-height items-center gap-(--layout-md) px-(--layout-control) sm:px-(--layout-gutter)">
          {state !== 'offline' && (
            <Button variant="plain" nativeClick aria-label={label} title={problem ?? label}
              aria-expanded={unavailable ? undefined : open}
              aria-current={!isAdding && unavailable && model.unavailable && model.selected === conn ? 'page' : undefined}
              onClick={() => unavailable ? model.openMachine(conn) : setExpandedId(open ? undefined : id)}
              className={cn(
                'flex project-row-height min-w-0 flex-1 items-center gap-(--layout-gap) text-left type-navigation-detail emphasis-label aria-expanded:text-foreground',
                navigationState,
              )}>
              {unavailable ? <CircleAlertIcon className="size-(--icon-row) shrink-0 text-err" />
                : <AddressIcon className="size-(--icon-row) shrink-0" />}
              <span className="min-w-0 truncate">{label}</span>
              {!unavailable && <ChevronIcon open={open} className="size-(--icon-row) shrink-0" />}
            </Button>
          )}
          {unavailable && (
            <Button variant="plain" nativeClick
              aria-label={`${checking ? 'Checking' : 'Retry'} connection to ${label}`}
              title={`${label} · ${problem ?? 'Checking'} · Retry`}
              aria-description={problem}
              aria-busy={checking || undefined} disabled={checking}
              onClick={() => {
                if (state !== 'online') {
                  void retry(conn);
                  return;
                }
                model.openMachine(conn);
                model.setRetryCount((count) => count + 1);
              }}
              className={cn('flex project-row-height items-center gap-(--layout-gap) type-navigation-detail emphasis-label text-dialog-hint hover:text-foreground',
                state === 'offline' && 'min-w-0 flex-1')}>
              {state === 'offline' && (
                <>
                  <span className="mr-auto truncate">{label}</span>
                  <Text variant="meta">Offline</Text>
                </>
              )}
              <RefreshIcon isBusy={checking} className="size-(--icon-row) shrink-0" />
            </Button>
          )}
        </div>
      </SwipeActions>
    );
    return (
      <>
        {row}
        {open && (
          <div className="settings-expanded">
            {expandedGroups ? (
              machineSections(expandedGroups).map((section) => navItem(section.id, section.title, conn))
            ) : (
              <Text as="p" variant="meta" role="status" className="flex session-row-height items-center px-(--layout-gutter)">Loading settings…</Text>
            )}
          </div>
        )}
      </>
    );
  };
  const addLabel = isAdding ? 'Cancel adding a machine' : 'Add machine';
  const AddIcon = isAdding ? MinusIcon : PlusIcon;
  const machineList = (
    <>
      {connectInNav && local.engine && (
        <div className="px-(--layout-gutter) py-(--layout-md)">
          <ThisComputer engine={local.engine} isUpdateShown={false} {...ENGINE_VERBS}
            onConnect={local.isGatewayOpen ? connectEngine : undefined} />
        </div>
      )}
      <MachineRows
        conns={gateways}
        renderNavigation={machineNav}
        health={health}
      />
    </>
  );
  return (
    <nav
      aria-label="Settings sections"
      className={cn(
        'flex min-h-0 w-full shrink-0 flex-col overflow-y-auto overscroll-contain bg-panel-2 sm:w-80',
        showPage && !needle && 'hidden sm:flex',
        needle && 'shrink-0 sm:flex-1 sm:shrink-0 sm:flex-none',
      )}
    >
      <div className="sticky top-0 z-10 flow-root bg-panel-2">
        <SearchInput ref={searchInput} shortcut="/" aria-label="Search settings" placeholder="Search settings"
          clearLabel="Clear settings search" clearOnEscape value={search} onChange={event => setSearch(event.target.value)} onClear={clearSearch} />
      </div>
      {!needle && (
        <>
          <div role="group" aria-label="Machines" className="pb-(--layout-xs)">
            <div className="flex project-row-height items-center justify-between px-(--layout-gutter) pointer-coarse:my-(--layout-input-reach)">
              <h3 className="type-navigation-section emphasis-heading">Machines</h3>
              <Button size="icon" className="edge-end-action" variant={isAdding ? 'cancel' : 'plain'} aria-label={addLabel} title={addLabel} aria-expanded={isAdding}
                onClick={() => {
                  setIsAdding((open) => !open);
                  clearSearchText();
                }}>
                <AddIcon className="size-(--icon-row)" />
              </Button>
            </div>
            {machineList}
          </div>
          {navItem('application')}
          {navItem('browser')}
          {navItem('plugins')}
          {model.hasPeople && navItem('people')}
        </>
      )}
    </nav>
  );
}

function GeneralPreferences({ model }: { model: SettingsDialogModel }) {
  const {
    gateways, local, pref, themeSave,
    err, search, chooseTheme, thinkingSave, appRows, isEngineShown, hasAppearance,
    isAppEmpty,
  } = model;
  return (
    <>
      {err && (
        <div className="px-(--layout-gutter) py-(--layout-section)">
          <Alert variant="destructive">{err}</Alert>
        </div>
      )}
      {isAppEmpty && (
        <Text as="p" role="status" variant="description" className="px-(--layout-gutter) py-(--layout-lg) text-center [overflow-wrap:anywhere]">
          No application settings match “{search.trim()}”.
        </Text>
      )}
      {hasAppearance && (
        <AppearanceRows theme={pref} status={themeSave.status} onTheme={chooseTheme} />
      )}
      <div className="min-w-0 bg-panel empty:hidden">
        {/* Only the desktop app has this state: Vis on this computer and its update. */}
        {local.engine && isEngineShown && (
          <div className="px-(--layout-gutter) py-(--layout-md)">
            <ThisComputer
              engine={local.engine}
              isChecking={local.isChecking}
              isCheckFailed={local.isCheckFailed}
              {...ENGINE_VERBS}
              onConnect={
                local.isGatewayOpen && !model.connectInNav && !isLocalPaired(gateways, local.gatewayId)
                  ? connectEngine
                  : undefined
              }
            />
          </div>
        )}
        {appRows.map((row) => (
          <FormLabel className="px-(--layout-gutter) py-(--layout-sm)" key={row.label} status={thinkingSave.status} label={row.label} hint={row.description}>
            {row.control}
          </FormLabel>
        ))}
      </div>
    </>
  );
}

function SettingsContent({ model, actions, title, machineAvailable, showIdentity }: {
  model: SettingsDialogModel;
  actions: HTMLDivElement | null;
  title: string;
  machineAvailable: boolean;
  showIdentity: boolean;
}) {
  const {
    providerMachineUrl, providerId, onRename, onSelectAddress, contextSession,
    speechPrefs, search, needle, changeSpeech, selected, page, setMachineGroups, setFailedUrl, diagOpen,
    setDiagOpen, health, retry, hiddenMachines, shownMachines, isDiagnosticsShown,
  } = model;
  const application = (
    <div className="@container">
      <GeneralPreferences model={model} />
      {isDiagnosticsShown && (
        <DiagnosticsPanel isOpen={diagOpen} onToggle={() => setDiagOpen((open) => !open)} />
      )}
    </div>
  );
  const machineSettings = (conn: GatewayConn, only?: MachineSection) => (
    <MachineSettings
      key={`${machineId(conn)}:${only ? model.retryCount : 0}`}
      gateway={conn}
      only={only}
      onReconnect={model.onAddMachine}
      speechPrefs={speechPrefs}
      onSpeechChange={changeSpeech}
      onGroups={(groups) => {
        if (!groups) {
          setFailedUrl(conn.url);
          return;
        }
        setFailedUrl((url) => url === conn.url ? undefined : url);
        setMachineGroups((known) => ({ ...known, [conn.url]: groups }));
      }}
      contextSessionId={contextSession?.url === conn.url ? contextSession.sid : undefined}
      isProvidersOpen={conn.url === providerMachineUrl}
      focusProviderId={conn.url === providerMachineUrl ? providerId : undefined}
      search={search}
    />
  );
  // A search shows every match at once: the machines with their open settings, then
  // this device's own rows. Without one, the page holds one section.
  const pageHeader = useMemo(() => ({ title, actions }), [title, actions]);
  return needle ? (
    <SettingsBandsOpen.Provider key="search" value>
      <div className="space-y-(--layout-sm)">
        {model.peopleFound && model.navItem('people')}
        {model.pluginsFound && model.navItem('plugins')}
        {shownMachines.length > 0 && (
          <MachineRows
            conns={shownMachines}
            health={health}
            openUrls={new Set(shownMachines.map((conn) => conn.url))}
            onRetry={retry}
            renderPanel={(conn) => machineSettings(conn)}
          />
        )}
        {hiddenMachines.length > 0 && (
          <Text as="p" role="status" variant="meta" className="px-(--layout-gutter) py-(--layout-md)">
            Hidden without matches: {hiddenMachines.map(machineLabel).join(', ')}
          </Text>
        )}
        <SettingsPage.Provider value={pageHeader}>{application}</SettingsPage.Provider>
        {model.browserFound && <BrowserSettings query={needle} />}
      </div>
    </SettingsBandsOpen.Provider>
  ) : model.isAdding ? (
    <SettingsPage.Provider value={pageHeader}>
      <ConnectionPanel>
        <div ref={model.addRef} className="w-full">
          <AddMachine
            onInvite={model.onInvite}
            onAdd={async (conn, makeActive) => {
              await model.onAddMachine(conn, makeActive);
              model.setIsAdding(false);
            }}
          />
        </div>
      </ConnectionPanel>
    </SettingsPage.Provider>
  ) : (
    <SettingsBandsOpen.Provider key={page} value>
      <SettingsPage.Provider value={pageHeader}>
        {page === 'browser' ? <BrowserSettings />
          : page === 'plugins' ? <PluginSettings gateways={model.gateways} initial={contextSession?.url ?? model.primaryUrl ?? undefined}
              session={model.pluginSession} onClose={model.onClose} />
          : page === 'people' ? model.peopleRole && <PeopleSettings key={model.peopleRole} role={model.peopleRole} onClose={model.onClose} />
          : page === 'application' || !selected ? application
          : (
            <>
              {showIdentity && <MachineIdentity key={`identity:${selected.url}`} conn={selected}
                onRename={onRename} onSelectAddress={onSelectAddress} />}
              {machineAvailable && machineSettings(selected, page)}
            </>
          )}
      </SettingsPage.Provider>
    </SettingsBandsOpen.Provider>
  );
}

function SettingsBreadcrumb({ model, title, showPage }: { model: SettingsDialogModel; title: string; showPage: boolean }) {
  const { needle, selected, page, setIsPageShown } = model;
  return (
    <span className="flex min-w-0 items-center gap-(--layout-gap)">
      {showPage && !needle && (
        <Button size="icon" variant="plain" className="sm:hidden" aria-label="All settings" onClick={() => {
          model.setIsAdding(false);
          setIsPageShown(false);
        }}>
          <ChevronIcon back className="mx-(--layout-pixel) size-(--icon-action)" />
        </Button>
      )}
      <Text as="p" variant="label" className="flex min-w-0 overflow-hidden whitespace-pre rhythm-row">
        <span className="shrink-0 text-dialog-hint">{'Settings / '}</span>
        {!needle && !model.isAdding && selected && !model.unavailable && isMachinePage(page) && (
          <>
            <span className="truncate text-dialog-hint">{machineLabel(selected)}</span>
            <span className="shrink-0 text-dialog-hint">{' / '}</span>
          </>
        )}
        <span aria-current="page" className="max-w-[65%] shrink-0 truncate emphasis-strong">{needle ? 'Search' : title}</span>
      </Text>
    </span>
  );
}

export function SettingsDialog(props: SettingsDialogProps) {
  // A deep link may arrive over another open page or a filtered search.
  const people = typeof location !== 'undefined' && location.hash === PEOPLE_SETTINGS_HASH;
  return <SettingsView key={people ? 'people' : props.startOnBrowser ? 'browser' : props.startOnPlugins ? 'plugins' : 'settings'} {...props} />;
}

function SettingsView(props: SettingsDialogProps) {
  const model = useSettingsDialog(props);
  const {
    notice, onDismissNotice, onClose, needle, selected, page, isPageShown, health, sectionTitle,
    hasIdentity,
  } = model;
  const machineAvailable = !selected || !isMachinePage(page) || health[selected.url]?.state === 'online' || health[selected.url]?.state === 'auth';
  const showIdentity = page === 'general' && hasIdentity;
  const showPage = model.isAdding || (isPageShown && (machineAvailable || showIdentity));
  const [actions, setActions] = useState<HTMLDivElement | null>(null);
  const title = model.isAdding ? 'Add machine' : model.unavailable && selected ? machineLabel(selected) : sectionTitle(page);

  return (
    // The app's ONE dialog component, as a screen over the whole window: sections on
    // the left, one section on the right. On a phone the list and the section take
    // turns, and the band's back returns to the list.
    <Dialog variant="screen" onOpenChange={() => onClose?.()}>
      <DialogContent
        title="Settings"
        className="settings-view border-0"
        onClose={onClose}
        actions={
          <div ref={setActions} className={cn(
            'grid size-9 shrink-0 place-items-center empty:hidden ',
            !showPage && 'max-sm:hidden',
          )} />
        }
        band={<SettingsBreadcrumb model={model} title={title} showPage={showPage} />}
      >
        {notice && (
          <Alert variant="destructive" dismiss={onDismissNotice ? { label: 'Dismiss', onClick: onDismissNotice } : undefined}>
            {notice}
          </Alert>
        )}
        <div className={cn('flex min-h-0 flex-1 flex-col sm:flex-row', needle ? 'settings-split' : 'sm:settings-split')}>
          <SettingsNavigation model={model} showPage={showPage} />
          <main
            aria-label={needle ? 'Search results' : title}
            className={cn(
              'settings-content min-h-0 min-w-0 flex-1 overflow-y-auto overscroll-contain pt-(--layout-sm) sm:border-l sm:border-edge-strong',
              !showPage && !needle && 'hidden sm:block',
            )}
          >
            <div className="mx-auto w-full max-w-4xl">
              <SettingsContent
                model={model}
                actions={actions}
                title={title}
                machineAvailable={machineAvailable}
                showIdentity={showIdentity}
              />
            </div>
          </main>
        </div>
      </DialogContent>
    </Dialog>
  );
}
