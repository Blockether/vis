import { type ReactNode, useCallback, useContext, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';

import type { GatewayConn, SpeechPrefs, ThemePref, Toggle, ToggleGroup } from '../lib/types';
import { GatewayClient } from '../lib/gateway';
import { useBrand } from '../lib/brand';
import { paintThemePref } from '../lib/theme';
import {
  setCodeShown,
  setStepsSummarized,
  useCodeShown,
  useStepsSummarized,
} from '../lib/transcript-display';
import {
  DEFAULT_SPEECH_PREFS,
  getSpeechPrefs,
  getThemePref,
  setThemePref,
  watchThemePref,
} from '../lib/storage';
import { speechOutput } from '../lib/speech';
import { MinusIcon, PlusIcon, SearchIcon } from '../components/icons';
import { AUTO_THEME_PREF, THEMES } from '../lib/themes.generated';
import { Alert } from '@/components/ui/alert';
import { DialogContent, Dialog } from '@/components/ui/dialog';
import { CloseButton, Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { ItemChoiceCell } from '@/components/ui/item';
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
import { MachineSettings, searchMachine } from './settings/MachineSettings';
import { machineLabel } from '../lib/fleet';
import { SettingsBandsOpen, SettingsColumn, SettingsPanel } from './settings/SettingsLayout';

/** A machine's identity across an address change: a URL is a property of it, not it. */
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
  onClose: () => void;
  /** The session open behind this dialog: its machine locks the rows that session's own scopes decide. */
  contextSession?: { url: string; sid: string };
}) {
  const showCode = useCodeShown();
  const local = useLocalEngine();
  const summarizeSteps = useStepsSummarized();
  const [pref, setPref] = useState<ThemePref>(AUTO_THEME_PREF);
  // A white label with a theme has one palette, so there is nothing to choose.
  const hasBrandTheme = useBrand().theme !== undefined;
  const [speechPrefs, setSpeechPrefs] = useState<SpeechPrefs>(DEFAULT_SPEECH_PREFS);
  const [pending, setPending] = useState<string | null>(null);
  const [err, setErr] = useState<string | null>(null);
  // Pairing opens INSIDE this dialog, as the first band of the machines column:
  // see the panel under that column's heading, and the band's ＋ that is its only door.
  const [isAdding, setIsAdding] = useState(false);
  const addRef = useRef<HTMLDivElement | null>(null);
  // One search for both columns: the application rows and each machine's own settings.
  const [search, setSearch] = useState('');
  // The band holds a search icon; it opens into the field and folds back when empty and left.
  const [isSearchOpen, setIsSearchOpen] = useState(false);
  const searchInput = useRef<HTMLInputElement>(null);
  const needle = search.toLowerCase().trim();
  const bandsOpen = useContext(SettingsBandsOpen);
  const hit = (...texts: string[]) => !needle || texts.join(' ').toLowerCase().includes(needle);
  const clearSearch = () => {
    setSearch('');
    searchInput.current?.focus();
  };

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
      onClose();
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

  // On a phone the columns stack and the machines lead, so the application's own
  // settings fold until asked for; side by side there is room and no fold exists.
  const [appOpen, setAppOpen] = useState(false);

  // The diagnostics band keeps its own fold at EVERY width: its facts are support
  // material this device reads a few times a year, not a setting it changes.
  const [diagOpen, setDiagOpen] = useState(false);

  const { health, retry } = useFleetHealth(gateways);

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
  // The heading names the one machine whose settings show, because a band scrolls its
  // row out of view. A sole online machine is always open; several open have no one name.
  const panelMachines = shownMachines.filter(
    (conn) => health[conn.url]?.state === 'online' && (shownMachines.length === 1 || openUrls.has(conn.url)),
  );
  const openMachine = panelMachines.length === 1 ? machineLabel(panelMachines[0]) : undefined;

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
  const appRows: { label: string; description?: string; control: ReactNode; isStacked?: boolean }[] = [
    {
      label: 'Code mode',
      description:
        'Show code and raw results before Activity. Turn off to show only Activity.',
      control: (
        <Switch
          label="Code mode"
          checked={showCode}
          onCheckedChange={setCodeShown}
        />
      ),
    },
    {
      label: 'Compact mode',
      description:
        'Fold the steps between progress notes into one row with their state, live views and time. Open the row to see their thinking, code and Activity. Turn off to show Activity for each step.',
      control: (
        <Switch
          label="Compact mode"
          checked={summarizeSteps}
          onCheckedChange={setStepsSummarized}
        />
      ),
    },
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
              <span aria-hidden className="h-7 w-[2.875rem] shrink-0 bg-panel-2 mouse:h-6 mouse:w-10" />
            ),
          },
        ]
      : []),
  ].filter((row) => hit(row.label, row.description ?? ''));
  const isEngineShown = hit('Vis on this computer', 'update');
  const isAutoThemeShown = hit('Theme', 'Auto', 'Follows the system');
  const themeChoices = THEMES.filter((choice) => hit('Theme', choice.label));
  const isThemeShown = !hasBrandTheme && (isAutoThemeShown || themeChoices.length > 0);
  const isDiagnosticsShown = hit('Diagnostics');
  const isAppEmpty =
    Boolean(needle) &&
    !(local.engine && isEngineShown) &&
    appRows.length === 0 &&
    !isThemeShown &&
    !isDiagnosticsShown;

  return (
    // The app's ONE dialog component, as a screen over the whole window: Settings has
    // its own search, two columns and drill-in panels, so a framed box over the chat
    // only took room from them.
    <Dialog variant="screen" onOpenChange={onClose}>
      <DialogContent
        title="Settings"
        onClose={onClose}
        band={isSearchOpen || search ? (
          <Input
            ref={searchInput}
            type="search"
            autoFocus
            className="max-w-md"
            icon={<SearchIcon className="size-4" />}
            action={search && <CloseButton aria-label="Clear settings search" onClick={clearSearch} />}
            aria-label="Search settings"
            placeholder="Search settings"
            value={search}
            onChange={(event) => setSearch(event.target.value)}
            onBlur={() => setIsSearchOpen(false)}
            onKeyDown={(event) => {
              // One Escape, one surface: the search clears, then folds, before the dialog closes.
              if (event.key === 'Escape' && (search || isSearchOpen)) {
                event.preventDefault();
                event.stopPropagation();
                if (search) clearSearch();
                else setIsSearchOpen(false);
              }
            }}
          />
        ) : (
          <Button size="icon" variant="ghost" aria-label="Search settings" onClick={() => setIsSearchOpen(true)}>
            <SearchIcon className="size-4" />
          </Button>
        )}
      >
        {/* A search opens every band, so a folded band cannot hide a match. The key
            mounts the bands again, because a band reads this only when it mounts. */}
        <SettingsBandsOpen.Provider key={needle ? 'search' : 'browse'} value={bandsOpen || Boolean(needle)}>
        {/* Each column scrolls ITSELF on desktop. One shared scroller made the short
            column a 1500px empty gutter: scrolling to a machine's Sandbox panel dragged
            Theme off the top of the screen for no reason. Below `sm:` the halves stack
            and the dialog body is the one scroller again. */}
        <div className="grid min-w-0 grid-cols-1 divide-y divide-edge-strong sm:min-h-0 sm:flex-1 sm:grid-cols-2 sm:divide-x sm:divide-y-0 sm:overflow-hidden">
          <SettingsColumn
            title="Machines"
            context={openMachine}
            action={
              /* Like Providers, the band uses one +/− toggle on the disclosure rail. */
              <Button
                size="icon"
                variant="ghost"
                align="trailing"
                aria-label={isAdding ? 'Cancel adding a machine' : 'Add a machine'}
                aria-expanded={isAdding}
                onClick={() => setIsAdding((open) => !open)}
              >
                {isAdding ? <MinusIcon className="size-4" /> : <PlusIcon className="size-4" />}
              </Button>
            }
          >
            {/* THE COG'S FIRST ANSWER IS THE FLEET. Reported over the machines screen:
                this should open when I click the cog. It did not — this column held a
                strip of bare machine NAMES and a `Pair machine` button whose only job
                was to CLOSE the dialog and navigate to a screen the app bar has no door
                to, so "which machines does this app know, and how do I add one?" was
                answered nowhere the cog could reach. The list and both ways to pair are
                now the very components that screen is made of: one object, and nothing
                leaves this dialog to reach it. It leads the dialog because it is what
                the cog was opened FOR — below `sm:` the columns stack in that order. */}
            {/* PAIRING IS A BAND IN THIS COLUMN, never a second dialog over the first.
                Reported from the settings dialog: the ＋ opened `Add a machine` as its
                own modal ON TOP of Settings — a dialog inside a dialog, with two close
                marks, two Escape targets, and the fleet the machine was about to join
                greyed out behind it. It opens where it belongs instead: the first band
                under the heading whose ＋ asked for it, carrying the same edge and
                rhythm as every other group of settings. It stays closed until it is
                asked for, so the cog still opens on the fleet it was pressed for. */}
            {isAdding && (
              <div ref={addRef}>
                <SettingsPanel title="Add a machine" defaultOpen>
                  <div className="p-3 sm:p-4">
                    <AddMachine
                      onAdd={async (conn, makeActive) => {
                        await onAddMachine(conn, makeActive);
                        setIsAdding(false);
                      }}
                    />
                  </div>
                </SettingsPanel>
              </div>
            )}
            {gateways.length > 0 ? (
              <MachineRows
                conns={shownMachines}
                alignMenuWithHeader
                openUrls={openUrls}
                primaryUrl={primaryUrl}
                health={health}
                onPick={toggleMachine}
                onRetry={retry}
                onMakePrimary={onMakePrimary}
                onRename={onRename}
                onForget={onRemove}
                onSelectAddress={onSelectAddress}
                renderPanel={(conn) => (
                  <MachineSettings
                    key={machineId(conn)}
                    gateway={conn}
                    speechPrefs={speechPrefs}
                    onSpeechChange={changeSpeech}
                    contextSessionId={contextSession?.url === conn.url ? contextSession.sid : undefined}
                    isProvidersOpen={conn.url === providerMachineUrl}
                    focusProviderId={conn.url === providerMachineUrl ? providerId : undefined}
                    search={search}
                  />
                )}
              />
            ) : (
              <Text as="p" variant="description" className="px-4 py-4 text-center">
                No paired machines.
              </Text>
            )}
            {hiddenMachines.length > 0 && (
              <Text as="p" role="status" variant="meta" className="border-t border-edge px-3 py-3 sm:px-4">
                Hidden without matches: {hiddenMachines.map(machineLabel).join(', ')}
              </Text>
            )}
          </SettingsColumn>

          <SettingsColumn
            title="Application"
            disclosure={{
              isOpen: appOpen || Boolean(needle),
              onToggle: () => setAppOpen((open) => !open),
              label: `${appOpen ? 'Hide' : 'Show'} application settings`,
            }}
          >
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
            <div className="min-w-0 divide-y divide-edge bg-panel empty:hidden">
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
                <div
                  key={row.label}
                  className={
                    row.isStacked
                      ? 'space-y-3 px-3 py-3 sm:px-4'
                      : 'flex items-center justify-between gap-4 px-3 py-3 sm:px-4'
                  }
                >
                  <div className="min-w-0 space-y-1">
                    <Text as="p" variant="label">
                      {row.label}
                    </Text>
                    {row.description && (
                      <Text as="p" variant="description">
                        {row.description}
                      </Text>
                    )}
                  </div>
                  {row.control}
                </div>
              ))}
            </div>
            {isThemeShown && (
              <SettingsPanel title="Theme">
                <div className="grid grid-cols-1 gap-px bg-edge">
                  {/* NO MODE COLUMN. Every theme is named `Blockether Light`, `Solarized
                      Dark`, `Vis Light`, so a trailing `light`/`dark` restated the last word
                      of its own row six times down the list. The name is the whole answer. */}
                  {isAutoThemeShown && (
                    <ItemChoiceCell
                      title="Auto"
                      sub="Follows the system"
                      variant="list"
                      selected={pref === AUTO_THEME_PREF}
                      isLeaf
                      disabled={pending?.startsWith('theme:') ?? false}
                      onClick={() => void chooseTheme(AUTO_THEME_PREF)}
                    />
                  )}
                  {themeChoices.map((choice) => (
                    <ItemChoiceCell
                      key={choice.id}
                      title={choice.label}
                      variant="list"
                      selected={pref === choice.id}
                      isLeaf
                      disabled={pending?.startsWith('theme:') ?? false}
                      onClick={() => void chooseTheme(choice.id)}
                    />
                  ))}
                </div>
              </SettingsPanel>
            )}
            {isDiagnosticsShown && (
              <DiagnosticsPanel isOpen={diagOpen} onToggle={() => setDiagOpen((open) => !open)} />
            )}
          </SettingsColumn>
        </div>
        </SettingsBandsOpen.Provider>
      </DialogContent>
    </Dialog>
  );
}
