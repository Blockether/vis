import {
  Fragment,
  Suspense,
  lazy,
  useCallback,
  useEffect,
  useId,
  useLayoutEffect,
  useRef,
  useState,
  type ReactNode,
} from 'react';
import type { GatewayConn } from '../lib/types';
import { useClock } from '../lib/clock';
import { GatewayClient, GatewayError } from '../lib/gateway';
import { parsePairing, parsePairingUrl } from '../lib/pairing';
import {
  REACH_HINT,
  REACH_LABEL,
  bestAddress,
  hostOf,
  mergeAddresses,
  normalizeGatewayUrl,
  reachOf,
} from '../lib/endpoints';
import { machineLabel, typedLabel } from '../lib/fleet';
import { onWake } from '../lib/wake';
import { hasHardwarePointer } from '../lib/pointer';
import { warm } from '../lib/warm';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { CopyButton } from '@/components/ui/copy-button';
import { Input } from '@/components/ui/input';
import { ItemConfirm, Item } from '@/components/ui/item';
import { Spinner } from '@/components/ui/spinner';
import { Text } from '@/components/ui/text';
import {
  AddressIcon,
  ChevronIcon,
  PencilIcon,
  RefreshIcon,
  SortIcon,
  StarIcon,
  TrashIcon,
} from './icons';
import { SwipeActions, type SwipeAction } from './SwipeActions';
import { DropdownMenu, DropdownMenuContent, DropdownMenuLabel, DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';

/**
 * THE MACHINES THIS DEVICE IS PAIRED WITH, AND THE WAY TO ADD ONE — two pieces,
 * not a screen.
 *
 * They used to be welded into `ConnectScreen`, which the shell reached only when
 * nothing was paired or the active gateway had died. Everywhere else the list of
 * machines was a switcher of bare names inside Settings, and pairing was a button
 * there that CLOSED the dialog and navigated to that screen. So the answer to
 * "which machines does this app know, and how do I add one?" lived behind a door
 * the app bar did not have — reported as: this should open when I click the cog.
 *
 * The pieces live here so the cog's Settings dialog and the unpaired/offline screen
 * render the SAME list and the SAME pairing controls, with one probe implementation
 * behind both.
 */

// The QR scanner drags in jsqr (~250 kB of source, a fifth of the launch chunk)
// plus the getUserMedia/canvas plumbing, and it is only ever mounted after an
// explicit tap on "Scan". Keep it out of the launch chunk and warm it on idle
// once these controls are up, so the tap still opens the camera immediately.
const QrScanner = lazy(() => import('./QrScanner').then((m) => ({ default: m.QrScanner })));

function prefetchScanner() {
  warm(import('./QrScanner'));
}

/**
 * Deadline for one reachability check. The platform's TCP timeout can exceed a
 * minute on iOS; the row should offer retry sooner, including when a tunnel stalls.
 */
const PROBE_TIMEOUT_MS = 9000;

/** How often the sweep re-asks every saved gateway whether it is still there. */
const PROBE_INTERVAL_MS = 6000;

/**
 * How long a verdict counts as EVIDENCE. Past this it is only a memory of a
 * gateway, and a memory must never be painted as a fact: a laptop whose lid
 * closes stops answering without telling anyone, so the last thing this app
 * measured — "online, 50ms" — stays literally true and completely wrong.
 *
 * One sweep period plus one probe deadline is the longest a machine that is
 * still answering can go without a fresh verdict, so anything older than that
 * is not late, it is unknown, and the row says so.
 */
const HEALTH_FRESH_MS = PROBE_INTERVAL_MS + PROBE_TIMEOUT_MS;

export type GwState = 'checking' | 'online' | 'offline' | 'auth';

export interface GwHealth {
  state: GwState;
  /** When this verdict was MEASURED. Required: a verdict with no age is a claim. */
  at: number;
  ms?: number;
  /** Why the last probe failed — printed on the row so red is diagnosable. */
  why?: string;
}

/**
 * Last probed verdict per gateway URL, kept for the app's lifetime. Both callers
 * unmount whenever their surface closes; without this, every return would repaint
 * each gateway as a pulsing "Checking…" until the next ping lands.
 *
 * It is a HEAD START, never a source of truth: `isFresh` decides whether an entry
 * may still be shown, so re-entering a surface hours later shows "Checking…" and
 * not the verdict from the last time the machine was alive.
 */
const lastHealth: Record<string, GwHealth> = {};
/** The last address seen for each machine id, so a verdict can follow an address switch. */
const lastUrlById: Record<string, string> = {};

/** Is this verdict recent enough to be shown as the machine's state? */
function isFresh(h?: GwHealth): h is GwHealth {
  return h != null && Date.now() - h.at < HEALTH_FRESH_MS;
}

/**
 * A red dot with no reason is undiagnosable: "offline" looks identical whether
 * the phone denied local-network access, the tunnel never came up, iOS killed
 * the socket, or the gateway answered with an HTTP error. So the probe reports
 * WHY, and the row prints it.
 *
 * An HTTP answer — any status — proves the address routes here; only a
 * transport failure means the address is unusable from this device.
 */
async function probeOnce(conn: GatewayConn): Promise<{ state: GwState; why?: string }> {
  const ctrl = new AbortController();
  const deadline = setTimeout(() => ctrl.abort(), PROBE_TIMEOUT_MS);
  try {
    await new GatewayClient(conn).health(ctrl.signal);
    return { state: 'online' };
  } catch (e) {
    if (e instanceof GatewayError) {
      // `status === 0` is this client's marker for "no HTTP answer at all" — a
      // transport failure or the deadline above — and it is NOT evidence that
      // the address routes here. Reading it as online painted a dead gateway
      // green with a latency, and, worse, told the shell the gateway had
      // recovered: that un-gated the session list, which failed, which gated it
      // again, mounting and failing thousands of times per second.
      if (e.status === 401) return { state: 'auth' };
      if (e.status > 0) return { state: 'online', why: e.message };
      return { state: 'offline', why: e.message };
    }
    if (ctrl.signal.aborted)
      return { state: 'offline', why: `no answer in ${PROBE_TIMEOUT_MS / 1000}s` };
    return { state: 'offline', why: (e as Error).message || 'network error' };
  } finally {
    clearTimeout(deadline);
  }
}

/**
 * Live reachability for every saved machine: probe on mount, then every 6s, so a
 * list shows which gateways are actually online, offline, or unauthorized — not
 * just which one is selected.
 *
 * `onRecovered` is how the offline gate lifts itself: answering again IS being
 * back, so the caller that put up the gate clears it the moment its own gateway
 * pings, instead of showing a red banner over a green dot.
 */
export function useFleetHealth(
  conns: GatewayConn[],
  watch?: { url?: string | null; onRecovered?: () => void },
): { health: Record<string, GwHealth>; retry: (conn: GatewayConn) => Promise<void> } {
  const [health, setHealth] = useState<Record<string, GwHealth>>(() => ({ ...lastHealth }));
  const probeInFlight = useRef(new Set<string>());

  // The live probe is the ONLY truth about reachability. Refs (not deps) so the
  // 6s sweep below never closes over a stale watched gateway or handler.
  const watchedUrlRef = useRef<string | null>(null);
  const recoverRef = useRef<(() => void) | undefined>(undefined);
  useLayoutEffect(() => {
    watchedUrlRef.current = watch?.url ?? null;
    recoverRef.current = watch?.onRecovered;
  }, [watch]);

  // Deduplicate per machine: a slow address must not block retrying another row.
  const probe = useCallback(async (list: GatewayConn[], forceChecking = false) => {
    // One writer for both the rendered state and the cross-mount cache, so the
    // dots survive leaving and re-entering the surface.
    const remember = (url: string, entry: GwHealth) => {
      lastHealth[url] = entry;
      setHealth((h) => ({ ...h, [url]: entry }));
    };
    await Promise.all(
      list.map(async (conn) => {
        // The app moves a machine to a better address after it proved that address
        // reachable. A fresh verdict of that machine follows it, so its open
        // settings do not hide for a "checking" sweep and lose a running sign-in.
        const before = conn.id ? lastUrlById[conn.id] : undefined;
        if (conn.id) lastUrlById[conn.id] = conn.url;
        const moved = before && before !== conn.url ? lastHealth[before] : undefined;
        if (!lastHealth[conn.url] && isFresh(moved)) remember(conn.url, moved);
        const known = lastHealth[conn.url];
        if (forceChecking || !isFresh(known)) {
          remember(conn.url, { state: 'checking', at: Date.now() });
        }
        if (probeInFlight.current.has(conn.url)) return;
        probeInFlight.current.add(conn.url);
        const started = Date.now();
        await (async () => {
          const { state, why } = await probeOnce(conn);
          remember(conn.url, {
            state,
            at: Date.now(),
            ms: Date.now() - started,
            ...(why ? { why } : {}),
          });
          // Recovery is declared by a PROBE, never by the memory of one: the
          // offline gate lifts on this call, and lifting it on a remembered
          // "online" put the shell in a mount/fail/gate loop.
          if (state === 'online' && conn.url === watchedUrlRef.current) recoverRef.current?.();
        })().finally(() => {
          probeInFlight.current.delete(conn.url);
        });
      }),
    );
  }, []);

  // `conns` is a fresh array on every parent refresh, and the parent refreshes
  // whenever a gateway answers or fails, so keying this effect on the array
  // identity restarted the interval AND fired an extra sweep per refresh — a
  // dead gateway turned that into a probe storm. Key on the addresses instead
  // and read the live list from a ref.
  const connsRef = useRef(conns);
  useLayoutEffect(() => {
    connsRef.current = conns;
  }, [conns]);
  const connsKey = conns.map((conn) => conn.url).join('\n');
  useEffect(() => {
    if (connsKey === '') return;
    void probe(connsRef.current);
    // No `document.visibilityState` guard: a Capacitor iOS webview keeps
    // reporting `hidden` after the app is already foreground (see `lib/wake`),
    // so that guard skipped the sweep exactly while the reader was looking at
    // the dots. A backgrounded app runs no timers anyway, which is the real
    // reason this does not drain a phone.
    const id = window.setInterval(() => void probe(connsRef.current), PROBE_INTERVAL_MS);
    // A frozen app measures nothing, so every verdict a wake finds is as old as
    // the sleep. Probe on the app's own wake bus rather than waiting out a tick.
    const offWake = onWake(() => void probe(connsRef.current));
    return () => {
      window.clearInterval(id);
      offWake();
    };
  }, [connsKey, probe]);

  const retry = useCallback((conn: GatewayConn) => probe([conn], true), [probe]);
  // The first render at a new address comes before its probe: lend it the fresh
  // verdict of the machine's previous address, as the probe above will.
  const lent = conns.filter((conn) => conn.id && !health[conn.url]);
  if (!lent.length) return { health, retry };
  const shown = { ...health };
  for (const conn of lent) {
    const before = lastUrlById[conn.id!];
    if (before && isFresh(health[before])) shown[conn.url] = health[before];
  }
  return { health: shown, retry };
}

interface GwHealthView {
  state: GwState;
  label: string;
  ms?: number;
  why?: string;
  textClass: string;
}

/**
 * The face of ONE machine's reachability, and the seam where a verdict stops
 * being shown. Painting the last measurement forever is the report this exists
 * for: the lid closed, nothing has answered since, and the dot stayed green
 * wearing the latency of a machine that was already gone.
 */
function healthView(h?: GwHealth): GwHealthView {
  // A latency and a reason belong to the verdict that measured them, so an
  // expired verdict takes both with it — nothing below reads the stale entry.
  const fresh = isFresh(h) ? h : undefined;
  const state = fresh?.state ?? 'checking';
  const { ms, why } = fresh ?? {};
  switch (state) {
    case 'online':
      return {
        state,
        label: 'Online',
        ms,
        why,
        textClass: 'text-dialog-hint',
      };
    case 'offline':
      return {
        state,
        label: 'Offline',
        ms,
        why,
        textClass: 'text-err',
      };
    case 'auth':
      return {
        state,
        label: 'Unauthorized',
        ms,
        why,
        textClass: 'text-warn-strong',
      };
    default:
      return {
        state,
        label: 'Checking…',
        ms,
        why,
        textClass: 'text-dialog-hint',
      };
  }
}

/**
 * WHICH ROUTE THIS DEVICE TAKES TO ONE MACHINE, asked ON that machine's own row.
 *
 * A gateway answers on several addresses at once — Tailscale, LAN, tunnel,
 * loopback — and pairing happens standing next to the machine, where the LAN
 * address always wins the race to reply. That address stops resolving the moment
 * the phone leaves the house, so the choice has to be visible, probeable and
 * pinnable.
 *
 * It was a SECOND LIST until now: an `Address` panel under the machine rows, which
 * existed only for the machine the settings column happened to be READING, vanished
 * whenever a machine had fewer than two addresses, and gave every address a sliding
 * row of its own with `Use` / `Pin` / `Auto` on it. So "which machine" and "which
 * route to it" were two lists asking one question — reported as: the addresses are
 * not in the slide of the machine line, it should be a dropdown after clicking bind
 * a different address. The address line under the name IS that control now, because
 * the line that SHOWS the binding is the line that changes it.
 */

/** Every address this device knows for one machine, most durable first. */
function addressesOf(conn: GatewayConn): string[] {
  return mergeAddresses([conn.url], conn.alts ?? []);
}

/**
 * Is there anything to choose between? One address and no pin is simply "the
 * address", and a dropdown holding a single row is noise, so that machine's row
 * carries no `Address` verb at all.
 */
function canBind(conn: GatewayConn): boolean {
  return addressesOf(conn).length > 1 || Boolean(conn.pinned);
}

/** What one address is worth from HERE, right now. */
type AddressReach = 'checking' | 'online' | 'offline';

/**
 * Probes every address of the machine whose menu is OPEN, and of no other.
 *
 * `conn` is null while nothing is open, so a fleet of ten machines never fans out
 * ten address sweeps for a question nobody asked; the row's own dot is what says
 * whether the machine answers at all (`useFleetHealth`).
 */
function useAddressReach(conn: GatewayConn | null): Record<string, AddressReach> {
  // Key on the CONTENTS, never on the array: `conn.alts` is a fresh array on every
  // reload, and depending on its identity re-ran the probe forever.
  const addressKey = conn ? addressesOf(conn).join(' ') : '';
  const token = conn?.token;
  const [reach, setReach] = useState<Record<string, AddressReach>>({});
  const [probeNonce, setProbeNonce] = useState(0);

  // A tailnet address is routable seconds *after* the phone wakes, and a probe
  // taken while the interface was still down would otherwise stay red for as long
  // as the menu is open.
  useEffect(() => onWake(() => setProbeNonce((n) => n + 1)), []);

  useEffect(() => {
    if (!addressKey) return;
    const addresses = addressKey.split(' ');
    let cancelled = false;
    const inFlight = new Set<AbortController>();
    setReach(Object.fromEntries(addresses.map((url) => [url, 'checking' as const])));

    // One controller PER address, never one shared across the batch: a single
    // deadline let the slowest address abort every probe still in flight and paint
    // reachable rows red by association.
    const probe = async (url: string): Promise<boolean> => {
      const ctrl = new AbortController();
      const deadline = setTimeout(() => ctrl.abort(), PROBE_TIMEOUT_MS);
      inFlight.add(ctrl);
      return (async () => {
        try {
          return await new GatewayClient({ url, token }).ping(ctrl.signal);
        } catch (cause) {
          // Reachable-but-unauthorized still proves the address routes here; only a
          // transport failure means the address is unusable from this device.
          return cause instanceof GatewayError;
        }
      })().finally(() => {
        clearTimeout(deadline);
        inFlight.delete(ctrl);
      });
    };

    void Promise.all(
      addresses.map(async (url) => {
        // Retry once before declaring an address dead. The first attempt is what
        // BRINGS a tailnet path up (handshake, relay fallback); judging the address
        // on that one cold attempt marks a working gateway red.
        let ok = await probe(url);
        if (!ok && !cancelled) ok = await probe(url);
        if (!cancelled) setReach((current) => ({ ...current, [url]: ok ? 'online' : 'offline' }));
      }),
    );

    return () => {
      cancelled = true;
      for (const ctrl of inFlight) ctrl.abort();
    };
  }, [addressKey, token, probeNonce]);

  return reach;
}

/** One address's verdict, in the dot the rest of this app measures reachability in. */
function ReachDot({ state }: { state: AddressReach }) {
  return (
    <span
      aria-hidden="true"
      className={`size-1.5 shrink-0 rounded-none ${
        state === 'online'
          ? 'bg-ok'
          : state === 'offline'
            ? 'bg-err'
            : 'animate-pulse bg-dialog-hint motion-reduce:animate-none'
      }`}
    />
  );
}

/**
 * THE DROPDOWN THE ROW'S `Address` VERB OPENS: every address this device knows for one
 * machine, the reach that makes each of them durable, which one is in use, which
 * one is not answering — and, while a choice is pinned, the way back to letting
 * this device pick.
 *
 * Picking an address PINS it: asking for a route by name is the explicit choice
 * that outranks the durability order, and it is the same commit the panel's `Use`
 * verb made. `Automatic` hands the rank back and lands on the most durable address
 * that answers.
 */
function AddressMenu({
  conn,
  at,
  onDismiss,
  onSelect,
}: {
  conn: GatewayConn;
  at: MenuPosition;
  onDismiss: () => void;
  onSelect: (url: string, pinned: boolean) => void;
}) {
  const reach = useAddressReach(conn);
  const name = machineLabel(conn);
  const urls = addressesOf(conn);
  return (
    <DropdownMenu open onOpenChange={onDismiss}><DropdownMenuContent label={`Addresses on ${name}`} at={at}>
      <DropdownMenuLabel>Bind {name} to…</DropdownMenuLabel>
      {urls.map((url) => {
        const state = reach[url] ?? 'checking';
        return (
          <DropdownMenuItem
            key={url}
            title={hostOf(url)}
            hint={REACH_HINT[reachOf(url)]}
            badge={url === conn.url ? 'in use' : state === 'offline' ? 'no answer' : undefined}
            icon={<ReachDot state={state} />}
            onSelect={() => onSelect(url, true)}
          />
        );
      })}
      {conn.pinned && (
        <DropdownMenuItem
          title="Automatic"
          hint="Follow the most durable address that answers"
          icon={<SortIcon className="size-4" />}
          onSelect={() =>
            onSelect(bestAddress(urls.filter((url) => reach[url] === 'online')) ?? conn.url, false)
          }
        />
      )}
    </DropdownMenuContent></DropdownMenu>
  );
}
/**
 * Paired machines render as one-line rows. A sole online machine's settings stay
 * visible under a static header; fleets disclose each machine independently.
 * Unavailable rows retry their connection, showing progress while checking.
 * Management verbs remain available through each row's `SwipeActions`.
 */
export function MachineRows({
  conns,
  selectedUrl,
  openUrls,
  renderPanel,
  primaryUrl,
  health,
  onPick,
  onRetry,
  actionLabel,
  alignMenuWithHeader = false,
  onMakePrimary,
  onRename,
  onForget,
  onSelectAddress,
}: {
  conns: GatewayConn[];
  /** The row painted "you are here", in a list whose rows are places to GO. */
  selectedUrl?: string | null;
  /**
   * Open machines in a fleet, by URL. Ignored for a sole machine, which stays open.
   * Opening one machine never closes another.
   */
  openUrls?: ReadonlySet<string>;
  /**
   * This machine's settings, mounted only while its row is open and online.
   */
  renderPanel?: (conn: GatewayConn) => ReactNode;
  primaryUrl?: string | null;
  health: Record<string, GwHealth>;
  onPick: (conn: GatewayConn) => void;
  /** Recheck only this machine without selecting it or opening settings. */
  onRetry?: (conn: GatewayConn) => void | Promise<void>;
  /** The word on the trailing edge when the row LEAVES for somewhere else. */
  actionLabel?: string;
  /** Settings rows align the menu mark with the section action above. */
  alignMenuWithHeader?: boolean;
  /** Rank this machine first: the app opens on it, and the row wears `PRIMARY`. */
  onMakePrimary?: (conn: GatewayConn) => void | Promise<void>;
  /** The name THIS DEVICE shows; `undefined` gives the machine its host back. */
  onRename?: (conn: GatewayConn, label: string | undefined) => void | Promise<void>;
  /** Deletes this machine's address and token from this device. */
  onForget?: (conn: GatewayConn) => void | Promise<void>;
  /**
   * Bind this machine to one of the addresses it answers on. Present only where a
   * machine can be MANAGED, so `ConnectScreen`'s list — where a row is a place to
   * go — carries no `Address` verb.
   */
  onSelectAddress?: (conn: GatewayConn, url: string, pinned: boolean) => void | Promise<void>;
}) {
  const [renaming, setRenaming] = useState<string | null>(null);
  const [draft, setDraft] = useState('');
  const [forgetting, setForgetting] = useState<string | null>(null);
  /** The machine whose address dropdown is open, and where it hangs. */
  const [binding, setBinding] = useState<{ url: string; at: MenuPosition } | null>(null);

  // One id per LIST, so a machine's panel can be named by the row that opens it.
  const listId = useId();
  // Escape unwinds THIS row's own surface first. Settings closes itself on an
  // Escape it hears on the window, so a rename opened inside it used to leave with
  // the whole dialog on one keystroke; a capture listener always runs before
  // that one, whatever order the two mounted in.
  useEffect(() => {
    if (renaming === null && forgetting === null && binding === null) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      setRenaming(null);
      setForgetting(null);
      setBinding(null);
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [renaming, forgetting, binding]);

  // The field holds only a label that a person typed on this device. The host
  // that pairing saved as the label is not one, so the field starts empty.
  function startRename(conn: GatewayConn) {
    setDraft(typedLabel(conn) ?? '');
    setRenaming(conn.url);
  }

  // An unnamed machine wears the name that its gateway reports, else its host,
  // so an EMPTY field means "no label of its own" — never that name typed back
  // in as a label. Leaving commits, as it does in every other name this app
  // edits in place: a phone keyboard is dismissed far more often than Enter is
  // pressed.
  function commitRename(conn: GatewayConn) {
    setRenaming(null);
    const next = draft.trim() || undefined;
    if (next !== typedLabel(conn)) void onRename?.(conn, next);
  }

  /** Hang this machine's addresses under the cell the press came from. */
  function openAddresses(conn: GatewayConn, anchor: HTMLElement) {
    const at = menuPosition(anchor.getBoundingClientRect(), MENU_WIDTH);
    if (at) setBinding({ url: conn.url, at });
  }

  // The open machine, re-read from the live list: the row it was opened from is
  // replaced whenever a probe answers or a name changes.
  const bound = binding ? (conns.find((c) => c.url === binding.url) ?? null) : null;
  // Rank marks only exist where there is a fleet to rank: see the header.
  const isFleet = conns.length > 1;
  // A panel that has opened stays mounted while its machine is not online, only hidden.
  // A backgrounded Android app loses the network, so a probe reports the machine offline.
  // Unmounting the panel then cancelled its running sign-in in the browser.
  const wantsPanel = (conn: GatewayConn) =>
    Boolean(renderPanel) && (!isFleet || Boolean(openUrls?.has(conn.url)));
  const panelKey = (conn: GatewayConn) => conn.id ?? conn.url;
  const [keptPanels, setKeptPanels] = useState<ReadonlySet<string>>(() => new Set());
  const kept = new Set(
    conns
      .filter(
        (conn) =>
          wantsPanel(conn) &&
          (healthView(health[conn.url]).state === 'online' || keptPanels.has(panelKey(conn))),
      )
      .map(panelKey),
  );
  if (kept.size !== keptPanels.size || [...kept].some((key) => !keptPanels.has(key)))
    setKeptPanels(kept);
  return (
    <div className="divide-y divide-edge">
      {conns.map((conn, index) => {
        const hv = healthView(health[conn.url]);
        const name = machineLabel(conn);

        if (renaming === conn.url)
          return (
            <div key={conn.url} className="flex min-h-12 items-center px-3 py-2 sm:px-4">
              <Input
                autoFocus
                value={draft}
                aria-label={`Rename ${name}`}
                placeholder={conn.name?.trim() || hostOf(conn.url)}
                autoCapitalize="none"
                autoCorrect="off"
                onChange={(event) => setDraft(event.target.value)}
                onBlur={() => commitRename(conn)}
                onKeyDown={(event) => {
                  if (event.key === 'Enter') event.currentTarget.blur();
                }}
              />
            </div>
          );

        if (forgetting === conn.url)
          return (
            <ItemConfirm
              key={conn.url}
              question={`Forget ${name}?`}
              confirmLabel="Yes, forget"
              onKeep={() => setForgetting(null)}
              onConfirm={() => {
                setForgetting(null);
                void onForget?.(conn);
              }}
            />
          );

        // THE VERBS OF THIS MACHINE, waiting under its own row's trailing edge and
        // reached by sliding it. A verb exists only when its handler does, so
        // `ConnectScreen`'s list carries none and never slides; the rank verb is
        // missing from the machine that already holds the rank.
        const isOnline = hv.state === 'online';
        const isChecking = hv.state === 'checking';
        const isStatic = isOnline && Boolean(renderPanel) && !isFleet;
        const isOpen = isOnline && wantsPanel(conn);
        const keepsPanel = kept.has(panelKey(conn));
        const Row = isStatic ? 'div' : Item;
        // The open row and the "you are here" row wear one paper: a list does one of
        // the two, and a machine standing out of it looks the same either way.
        const isMarked = isOpen || conn.url === selectedUrl;
        const isPrimaryMark = isFleet && conn.url === primaryUrl;
        const panelId = `${listId}-machine-${index}`;
        // Is there a route to CHOOSE? One address and no pin is simply "the address".
        const bindable = Boolean(onSelectAddress) && canBind(conn);
        const actions: SwipeAction[] = [];
        if (onMakePrimary && conn.url !== primaryUrl)
          actions.push({
            key: 'primary',
            label: 'Primary',
            name: 'Make primary',
            icon: <StarIcon className="size-4" />,
            // The one verb here that is a RANK rather than an edit, so it wears the
            // amber every rank mark in this app wears — the same slab `Star` has.
            tone: 'accent',
            onSelect: () => void onMakePrimary(conn),
          });
        if (onRename)
          actions.push({
            key: 'rename',
            label: 'Rename',
            name: 'Rename',
            icon: <PencilIcon className="size-4" />,
            onSelect: () => startRename(conn),
          });
        if (bindable)
          actions.push({
            key: 'address',
            label: 'Address',
            name: 'Bind to another address',
            icon: <AddressIcon className="size-4" />,
            onSelect: (anchor) => openAddresses(conn, anchor),
          });
        if (onForget)
          actions.push({
            key: 'forget',
            label: 'Forget',
            name: 'Forget',
            icon: <TrashIcon className="size-4" />,
            tone: 'danger',
            onSelect: () => setForgetting(conn.url),
          });

        return (
          <div key={conn.id ?? conn.url} className="min-w-0">
            <SwipeActions label={name} actions={actions} alignMenuWithHeader={alignMenuWithHeader}>
              {/* The paper belongs to the whole row: a machine standing open is one
                  slab, and its own settings hang under that slab. */}
              <div className={`min-w-0 ${isMarked ? 'bg-panel-2' : ''}`}>
                <Row
                  {...(!isStatic && { selected: isMarked })}
                  onClick={
                    isStatic
                      ? undefined
                      : () => {
                          if (isOnline) onPick(conn);
                          else if (!isChecking) void onRetry?.(conn);
                        }
                  }
                  className={
                    isStatic
                      ? 'flex min-h-12 min-w-0 items-center gap-3 px-3 py-2 sm:px-4'
                      : 'min-w-0 gap-3'
                  }
                  aria-label={
                    !isOnline
                      ? `${isChecking ? 'Checking' : 'Retry'} connection to ${name}`
                      : undefined
                  }
                  aria-disabled={isChecking || (!isOnline && !onRetry) || undefined}
                  aria-busy={isChecking || undefined}
                  aria-expanded={isOnline && renderPanel && isFleet ? isOpen : undefined}
                  aria-controls={isOpen && isFleet ? panelId : undefined}
                >
                  {/* A machine that does not answer says so in its own name: the name takes
                      the state ink, and the state follows it in brackets, as a rank does. */}
                  <span
                    className={`flex min-w-0 flex-1 items-center gap-2 ${isOnline || isChecking ? '' : hv.textClass}`}
                  >
                    <Text variant="label" ink={isOnline || isChecking ? undefined : 'inherit'} className="truncate">
                      {name}
                    </Text>
                    {!isOnline && (
                      <span className={`shrink-0 ${hv.textClass}`} title={hv.why ?? hv.label}>
                        <Text variant="meta" ink="inherit">
                          ({hv.label.toLowerCase()})
                        </Text>
                      </span>
                    )}
                    {isPrimaryMark && (
                      <Text variant="meta" className="shrink-0">
                        (primary)
                      </Text>
                    )}
                    {/* `Primary` already says why this device stays on the row. */}
                    {conn.pinned && !isPrimaryMark && (
                      <Text variant="meta" className="shrink-0">
                        (pinned)
                      </Text>
                    )}
                  </span>
                  {isOnline && hv.ms != null && (
                    <span className={`shrink-0 ${hv.textClass}`} title={hv.why ?? hv.label}>
                      <Text variant="meta" ink="inherit">
                        {`${hv.ms}ms`}
                      </Text>
                    </span>
                  )}
                  {isOnline && actionLabel && (
                    <Text variant="meta" className="shrink-0" aria-hidden="true">
                      {actionLabel}
                    </Text>
                  )}
                  {!isOnline ? (
                    <RefreshIcon isBusy={isChecking} className="size-3 shrink-0 text-dialog-hint" />
                  ) : (
                    ((renderPanel && isFleet) || actionLabel) && (
                      <ChevronIcon open={isOpen} className="size-3 shrink-0 text-dialog-hint" />
                    )
                  )}
                </Row>
              </div>
            </SwipeActions>
            {renderPanel && (
              <CollapsibleContent
                id={panelId}
                open={isOpen}
                isKept={keepsPanel}
                className={`min-w-0 ${isFleet ? 'border-l border-edge-strong' : ''}`}
              >
                {() => renderPanel(conn)}
              </CollapsibleContent>
            )}
          </div>
        );
      })}
      {bound && onSelectAddress && binding && (
        <AddressMenu
          conn={bound}
          at={binding.at}
          onDismiss={() => setBinding(null)}
          onSelect={(url, pinned) => {
            setBinding(null);
            void onSelectAddress(bound, url, pinned);
          }}
        />
      )}
    </div>
  );
}

/**
 * The wait BEFORE the camera: the scanner is a lazy chunk, so on a cold tap
 * there is a fetch between "Scan QR" and the scanner's own first frame. With a
 * `null` fallback that fetch was a blank screen with nothing on it at all — the
 * first of the silences this pairing flow was reported for. The scanner narrates
 * every wait it owns; this narrates the one before it exists.
 */
function ScannerOpening({ onCancel }: { onCancel: () => void }) {
  return (
    <div className="fixed inset-0 z-50 flex flex-col bg-black">
      <div className="grid flex-1 place-items-center px-6" role="status" aria-live="polite">
        <div className="flex flex-col items-center gap-2 text-center">
          <span className="font-mono text-display text-accent">
            <Spinner />
          </span>
          <p className="font-mono text-ui text-white">Opening the scanner…</p>
        </div>
      </div>
      <div className="border-t border-edge-strong bg-panel px-[max(0.75rem,env(safe-area-inset-left))] pb-[max(0.75rem,env(safe-area-inset-bottom))] pr-[max(0.75rem,env(safe-area-inset-right))] pt-3">
        <Button variant="secondary" className="w-full" onClick={onCancel}>
          Cancel
        </Button>
      </div>
    </div>
  );
}

/**
 * One advertised address of the machine being paired, and the last thing this
 * device learned about it. `probing` is a fact with an age like any other
 * verdict here — it is what the panel is counting down against.
 */
interface CandidateProbe {
  url: string;
  state: 'probing' | 'online' | 'unauthorized' | 'unreachable';
  /** Measured round trip, so an address that answered says how well. */
  ms?: number;
  /** Why this address failed — the row prints it, so red is diagnosable. */
  why?: string;
}

/** A pairing attempt in flight: which machine, which addresses, since when. */
interface PairRun {
  /** The machine as the payload named it, before any address has won. */
  label: string;
  candidates: CandidateProbe[];
  startedAt: number;
}

/**
 * Probe ONE advertised address, under this app's own deadline.
 *
 * The client's request timeout is 30s, which is the right budget for a screen
 * asking a gateway it already trusts for real work, and completely wrong for
 * pairing: a QR carries one `alt=` per routable interface on that machine, most
 * of which are virtual bridges no phone can reach, and every one of them cost
 * the full 30s before this had a deadline of its own. `PROBE_TIMEOUT_MS` is the
 * same bound the fleet sweep uses, for the same reason.
 *
 * `health()` rather than `ping()` because `ping` swallows the reason: an address
 * that fails must be able to say WHY on its row. The verdicts are identical —
 * only a 2xx `/healthz` is a pairable address, a 401 is reachable-but-refused.
 *
 * `/healthz` answers without the token, so it cannot prove the token. A gateway
 * that demands one also guards `/v1/capabilities`, and a 401 there means the
 * token is missing or wrong. Any other failure keeps the `/healthz` verdict.
 */
async function probeCandidate(
  base: Omit<GatewayConn, 'alts'>,
  url: string,
  signal: AbortSignal,
): Promise<Omit<CandidateProbe, 'url'>> {
  const started = Date.now();
  const deadline = new AbortController();
  const timer = window.setTimeout(() => deadline.abort(), PROBE_TIMEOUT_MS);
  const giveUp = () => deadline.abort();
  signal.addEventListener('abort', giveUp, { once: true });
  try {
    const client = new GatewayClient({ ...base, url });
    await client.health(deadline.signal);
    try {
      await client.capabilities(deadline.signal, { force: true });
    } catch (e) {
      if (e instanceof GatewayError && e.status === 401) throw e;
    }
    return { state: 'online', ms: Date.now() - started };
  } catch (e) {
    const ms = Date.now() - started;
    if (e instanceof GatewayError && e.status === 401) return { state: 'unauthorized', ms };
    if (signal.aborted) return { state: 'unreachable', ms, why: 'stopped' };
    if (deadline.signal.aborted)
      return { state: 'unreachable', ms, why: `no answer in ${PROBE_TIMEOUT_MS / 1000}s` };
    const why = e instanceof GatewayError ? e.message : (e as Error).message;
    return { state: 'unreachable', ms, why: why || 'no route to this address' };
  } finally {
    window.clearTimeout(timer);
    signal.removeEventListener('abort', giveUp);
  }
}

/**
 * The most DURABLE address that works, decided as early as it can be known.
 *
 * Every candidate is probed at once and each verdict is reported the moment it
 * lands, so the panel fills in rather than sitting on one word. Durability, not
 * speed, picks the winner — pairing happens standing next to the machine, where
 * the LAN address always replies first, and saving that one pins the app to an
 * address that dies at the front door.
 *
 * Because `candidates` arrives most-durable-first, the winner is the first
 * address that answers with nothing unresolved ahead of it: no address still in
 * flight below that rank can beat it, so none is waited on. With the tailnet
 * address up that ends pairing in its own round trip instead of holding the
 * whole run open for every dead bridge address in the QR.
 */
function bestReachable(
  base: Omit<GatewayConn, 'alts'>,
  candidates: readonly string[],
  report: (url: string, verdict: Omit<CandidateProbe, 'url'>) => void,
  signal: AbortSignal,
): Promise<{ chosen?: string; unauthorized: boolean }> {
  return new Promise((resolve) => {
    const verdicts: (boolean | undefined)[] = candidates.map(() => undefined);
    let unauthorized = false;
    let done = false;
    const decide = () => {
      if (done) return;
      for (let i = 0; i < verdicts.length; i += 1) {
        // A more durable address has not answered yet, and it would outrank
        // anything already in hand: nothing can be decided.
        if (verdicts[i] === undefined) return;
        if (verdicts[i]) {
          done = true;
          resolve({ chosen: candidates[i], unauthorized });
          return;
        }
      }
      done = true;
      resolve({ chosen: undefined, unauthorized });
    };
    candidates.forEach((url, index) => {
      void probeCandidate(base, url, signal).then((verdict) => {
        verdicts[index] = verdict.state === 'online';
        if (verdict.state === 'unauthorized') unauthorized = true;
        report(url, verdict);
        decide();
      });
    });
    decide();
  });
}

/** What one candidate row says about itself right now. */
function candidateView(probe: CandidateProbe): { note: string; textClass: string } {
  switch (probe.state) {
    case 'online':
      return { note: probe.ms != null ? `${probe.ms}ms` : 'answered', textClass: 'text-ok' };
    case 'unauthorized':
      return { note: 'token refused', textClass: 'text-warn-strong' };
    case 'unreachable':
      return { note: probe.why ?? 'no answer', textClass: 'text-err' };
    default:
      return { note: 'trying\u2026', textClass: 'text-dialog-hint' };
  }
}

/**
 * THE MARK COLUMN of the pairing report, and the inset every address hangs on: the
 * header's own `px-3`, this 1rem mark and the `gap-2` beside it — `pl-9`. The rows
 * stood on the card's own edge instead, a step to the left of the title over them,
 * so one machine's report read as a heading with a list sliding out from under it.
 */
const PROBE_MARK = 'flex w-4 shrink-0 justify-center';
const PROBE_ROW = 'pl-9 pr-3';

/**
 * WHAT IS HAPPENING WHILE A MACHINE IS BEING PAIRED — reported as it happens.
 *
 * This is the panel the report exists for: the scanner narrates every wait it
 * has, states that iOS may be about to ask for permission and says when it is
 * taking too long, and then it decoded a code and handed off to a probe whose
 * entire account of itself was the word `Checking…` on a button it had just
 * disabled. Which machine, how many addresses it advertised, which of them have
 * already answered, why the others failed and how much longer this can possibly
 * take were all known here and none of it was on screen.
 *
 * So the panel names the machine, lists every advertised address by the reach
 * that makes it durable, marks each one as it settles, and counts the deadline
 * down — a wait with a stated end. `Stop` is there because a wait nobody can
 * end is the same dead screen with a spinner on it.
 */
function PairingProgress({
  run,
  secondsLeft,
  onStop,
}: {
  run: PairRun;
  secondsLeft: number;
  onStop: () => void;
}) {
  const settled = run.candidates.filter((c) => c.state !== 'probing').length;
  const plural = run.candidates.length === 1 ? 'address' : 'addresses';
  return (
    <div
      className="mt-3 overflow-hidden border border-edge-strong bg-panel"
      role="status"
      aria-live="polite"
    >
      <header className="flex items-center gap-2 border-b border-edge-strong bg-panel-2 px-3 py-2.5">
        <span className={PROBE_MARK}>
          <Spinner tone="accent" />
        </span>
        <span className="min-w-0 flex-1">
          <Text variant="label" className="block truncate">
            Pairing with {run.label}
          </Text>
          <Text variant="meta" className="mt-0.5 block">
            Trying {run.candidates.length} {plural} · {settled} of {run.candidates.length} answered
            · up to {secondsLeft}s left
          </Text>
        </span>
        <Button variant="secondary" onClick={onStop}>
          Stop
        </Button>
      </header>
      <ul className="divide-y divide-edge">
        {run.candidates.map((probe) => {
          const view = candidateView(probe);
          return (
            <li key={probe.url} className={`flex items-baseline gap-2 py-2 ${PROBE_ROW}`}>
              <Text variant="meta" className="shrink-0">
                {REACH_LABEL[reachOf(probe.url)]}
              </Text>
              <Text variant="meta" className="min-w-0 flex-1 truncate">
                {hostOf(probe.url)}
              </Text>
              <span className={`shrink-0 ${view.textClass}`}>
                <Text variant="meta" ink="inherit">
                  {view.note}
                </Text>
              </span>
            </li>
          );
        })}
      </ul>
    </div>
  );
}

/**
 * ONE STEP OF THE PAIRING PAGE: a mono ordinal in the mark column and, on the shared
 * left edge beside it, the step's name and whatever it holds — prose, a command, the
 * field. The ordinal is the only mark; the order IS the explanation.
 */
function PairStep({ n, title, children }: { n: number; title: string; children: ReactNode }) {
  return (
    <li
      className={`grid grid-cols-[1.5rem_minmax(0,1fr)] gap-x-2 ${
        n > 1 ? '@3xl:border-l @3xl:border-edge-strong @3xl:pl-6' : ''
      }`}
    >
      <span
        aria-hidden="true"
        className="pt-px font-mono text-body font-black tabular-nums text-accent-ink"
      >
        {n}
      </span>
      <div className="min-w-0 space-y-2">
        <Text as="h3" variant="heading">
          {title}
        </Text>
        {children}
      </div>
    </li>
  );
}

/**
 * ONE WAY IN, on a phone: the choice's name on the shared left edge and what it
 * holds under it. No ordinal — the two ways are alternatives, not an order.
 */
function PairChoice({ title, children }: { title: string; children: ReactNode }) {
  return (
    <section className="min-w-0 space-y-2">
      <Text as="h3" variant="heading">
        {title}
      </Text>
      {children}
    </section>
  );
}

/**
 * A COMMAND TO RUN SOMEWHERE ELSE, and the one way to take it there. It is the copy
 * chip beside a mono line, never a code block a finger has to select: the reader is
 * on the phone or at this screen, and the terminal is on the other machine.
 */
export function PairCommand({ value, isInline = false }: { value: string; isInline?: boolean }) {
  if (isInline) {
    return <code className="font-mono text-accent-ink">{value}</code>;
  }
  return (
    <div className="flex items-center gap-2 border border-field-edge bg-input py-1 pl-3 pr-1">
      {/* A narrow column wraps the command, and a browser will break a word at the
          hyphen inside `--require-token`; a flag torn in two is a different flag. Each
          word is one unbreakable box, so the line only ever wraps between words. */}
      <code className="min-w-0 flex-1 font-mono text-ui text-white">
        {value.split(' ').map((word, index) => (
          <Fragment key={index}>
            {index > 0 ? ' ' : null}
            <span className="inline-block">{word}</span>
          </Fragment>
        ))}
      </code>
      <CopyButton value={value} label="Copy command" size="sm">
        Copy
      </CopyButton>
    </div>
  );
}

/**
 * THE ONE WAY IN, explained in the order it happens: the pairing link (or its QR)
 * printed by `vis-agent gateway pair`, scanned or pasted, or an address typed by hand.
 * All of it ends in the same handshake, so all of it reports the same reason when a
 * machine cannot be reached.
 *
 * It used to be two cards, "Pairing link" and "URL + token", each with its own verb:
 * two forms for one handshake, stretched across a desktop with the reader left to
 * work out which was theirs — and neither said what to run on the other machine.
 */
export function AddMachine({
  onAdd,
}: {
  onAdd: (conn: GatewayConn, makeActive?: boolean) => Promise<void>;
}) {
  // ONE FIELD TAKES WHATEVER THE TERMINAL PRINTED: the `vis://` link, its JSON, or
  // a bare address. Two forms for one handshake made the reader choose between
  // them before knowing what the difference was; the difference is a token, and
  // only a bare address is missing one, so that is the only time it is asked for.
  const [payload, setPayload] = useState('');
  const [token, setToken] = useState('');
  const [msg, setMsg] = useState<{ kind: 'ok' | 'warn' | 'err'; text: string } | null>(null);
  const [busy, setBusy] = useState(false);
  const [scanning, setScanning] = useState(false);
  const [run, setRun] = useState<PairRun | null>(null);
  // The countdown's clock. A stated deadline that does not move is a label, not
  // a report, so this ticks only while a run is live and stops with it.
  const now = useClock(run !== null);
  const stopRef = useRef<AbortController | null>(null);

  // Nothing may keep probing for a surface that is gone: leaving the dialog
  // mid-pair aborted nothing and the panel's timer went on ticking.
  useEffect(() => () => stopRef.current?.abort(), []);

  // A QR is scanned by the device in your HAND, pointed at the screen that printed
  // it. Under a mouse this app IS that screen — a laptop's camera faces the reader,
  // not the terminal — so the verb is not offered and its chunk is never fetched.
  const canScan = !hasHardwarePointer();

  // Warm the scanner chunk once these controls are idle. Whoever is here is one
  // tap away from "Scan", and the fetch is off the launch critical path.
  useEffect(() => {
    if (!canScan) return undefined;
    const ric = window.requestIdleCallback;
    if (typeof ric !== 'function') {
      const id = window.setTimeout(prefetchScanner, 1200);
      return () => window.clearTimeout(id);
    }
    const handle = ric(prefetchScanner, { timeout: 3000 });
    return () => window.cancelIdleCallback?.(handle);
  }, [canScan]);

  // Handshake first: never save a gateway we cannot reach. We only persist a
  // gateway that actually answered — an unreachable URL/QR is rejected with a
  // clear reason, and every address it advertised says which one it was.
  //
  // A pairing payload carries `alts` (the gateway's other reachable hosts:
  // Tailscale, LAN, tunnel). All of them are kept on the connection so a later
  // failover/upgrade has somewhere to go; `bestReachable` decides which one this
  // device connects on, and reports the whole race while it runs.
  async function tryConn(conn: GatewayConn) {
    const { alts, ...base } = conn;
    const candidates = mergeAddresses([base.url], alts);
    const ctrl = new AbortController();
    stopRef.current?.abort();
    stopRef.current = ctrl;
    setBusy(true);
    setMsg(null);
    setRun({
      label: hostOf(conn.url),
      startedAt: Date.now(),
      candidates: candidates.map((candidate) => ({ url: candidate, state: 'probing' as const })),
    });
    const report = (candidate: string, verdict: Omit<CandidateProbe, 'url'>) =>
      setRun((current) =>
        current
          ? {
              ...current,
              candidates: current.candidates.map((probe) =>
                probe.url === candidate ? { ...probe, ...verdict } : probe,
              ),
            }
          : current,
      );

    const pair = async () => {
      const { chosen, unauthorized } = await bestReachable(base, candidates, report, ctrl.signal);
      // Stop means STOP, and the banner promises nothing was saved. Aborting the
      // run settles whatever was still in flight, so an address that had already
      // answered would otherwise be chosen and paired by the act of giving up.
      if (ctrl.signal.aborted) {
        setMsg({
          kind: 'warn',
          text: `Stopped pairing with ${hostOf(conn.url)}. Nothing was saved.`,
        });
        return;
      }
      if (chosen) {
        const candidate: GatewayConn = {
          ...base,
          url: chosen,
          label: hostOf(chosen),
          ...(candidates.length > 1 ? { alts: candidates } : {}),
        };
        await onAdd(candidate);
        const via = REACH_LABEL[reachOf(chosen)].toLowerCase();
        setMsg({ kind: 'ok', text: `Connected to ${candidate.label} (${via})` });
        setPayload('');
        setToken('');
        return;
      }
      if (unauthorized) {
        setMsg({
          kind: 'err',
          text: `${hostOf(conn.url)} is reachable but rejected the token. Check the bearer token from \u2018vis-agent gateway pair\u2019.`,
        });
        return;
      }
      setMsg({
        kind: 'err',
        text:
          candidates.length > 1
            ? `Can't reach ${candidates.map(hostOf).join(' or ')}. Check you're on the same network/Tailscale and that vis is running there.`
            : `Can't reach ${hostOf(conn.url)}. Check the URL, that you're on the same network/Tailscale, and that vis is running on that machine.`,
      });
    };
    await pair().catch((e: unknown) => {
      setMsg({ kind: 'err', text: `Can't reach ${hostOf(conn.url)}: ${(e as Error).message}` });
    }).finally(() => {
      if (stopRef.current === ctrl) stopRef.current = null;
      setRun(null);
      setBusy(false);
    });
  }

  // A pairing link carries its own token; a typed address may skip the scheme,
  // so it is supplied instead of refused, and the token field stands beside it.
  const link = parsePairingUrl(payload);
  const address = link ? null : normalizeGatewayUrl(payload);
  const asksToken = Boolean(address);

  async function add() {
    if (link) {
      await tryConn(link);
      return;
    }
    if (!address) {
      setMsg({
        kind: 'err',
        text: `"${payload.trim()}" is not a pairing link or a machine address`,
      });
      return;
    }
    await tryConn({ url: address, token: token.trim() || undefined, label: hostOf(address) });
  }

  const secondsLeft = run
    ? Math.max(
        0,
        Math.ceil((run.startedAt + PROBE_TIMEOUT_MS - Math.max(now, run.startedAt)) / 1000),
      )
    : 0;

  // The field and its verb stay one row at every width: a hint standing between them
  // read as a third option. What else the field takes is said ABOVE it, as prose —
  // inside the placeholder, "or" looked like part of the address.
  const field = (
    <div className="flex items-start gap-2">
      <div className="min-w-0 flex-1 space-y-2">
        <Input
          aria-label="Pairing link or machine address"
          placeholder="vis://gateway?url=…&amp;token=…"
          value={payload}
          onChange={(event) => setPayload(event.target.value)}
          onKeyDown={(event) => {
            if (event.key === 'Enter' && payload && !busy) void add();
          }}
          autoCapitalize="none"
          autoCorrect="off"
        />
        {asksToken && (
          <Input
            aria-label="Bearer token"
            placeholder="Bearer token (optional on loopback)"
            value={token}
            onChange={(event) => setToken(event.target.value)}
            autoCapitalize="none"
            autoCorrect="off"
          />
        )}
      </div>
      <Button
        variant={canScan ? 'secondary' : 'primary'}
        className="shrink-0"
        onClick={add}
        disabled={busy || !payload}
      >
        {busy ? 'Pairing…' : 'Pair'}
      </Button>
    </div>
  );

  return (
    <div className="@container min-w-0">
      {scanning && (
        <Suspense fallback={<ScannerOpening onCancel={() => setScanning(false)} />}>
          <QrScanner
            onResult={(raw) => {
              setScanning(false);
              const conn = parsePairing(raw);
              if (!conn) {
                setMsg({ kind: 'err', text: 'QR is not a Vis pairing code' });
                return;
              }
              void tryConn(conn);
            }}
            onCancel={() => setScanning(false)}
          />
        </Suspense>
      )}

      {/* THE PAGE IS THE INSTRUCTIONS. Where a camera faces the terminal — a phone in the
          hand — the page is a DECISION between the two ways the code gets here: scan it,
          or paste the link. Where there is no camera it is three numbered steps in the
          order they happen: the command on the other machine, how its answer gets here,
          and the field that takes it — stacked on one left edge in a column, side by
          side on a page; the component's own width says which, not the viewport. */}
      {canScan ? (
        <div className="min-w-0 space-y-4">
          <PairChoice title="Scan the QR code">
            <Text as="p" variant="description">
              On the machine that runs vis, <PairCommand value="vis-agent gateway pair" isInline />{' '}
              shows it in the terminal.
            </Text>
            <Button
              variant="primary"
              className="w-full"
              onClick={() => setScanning(true)}
              disabled={busy}
            >
              Scan QR
            </Button>
          </PairChoice>
          <div aria-hidden="true" className="flex items-center gap-3">
            <span className="h-px flex-1 bg-edge-strong" />
            <Text variant="meta">or</Text>
            <span className="h-px flex-1 bg-edge-strong" />
          </div>
          <PairChoice title="I have a pairing link">
            <Text as="p" variant="description">
              The line under the QR code, or a machine address like{' '}
              <code className="font-mono text-white">10.0.0.5:7890</code>.
            </Text>
            {field}
          </PairChoice>
        </div>
      ) : (
        <ol className="min-w-0 space-y-5 @3xl:grid @3xl:grid-cols-3 @3xl:gap-x-6 @3xl:space-y-0">
          <PairStep n={1} title="On the machine that runs vis">
            <Text as="p" variant="description">
              Start the gateway where this device can reach it. It prints a QR code and a pairing
              link.
            </Text>
            <PairCommand value="vis-agent gateway start --host 0.0.0.0 --require-token --pair" />
            <Text as="p" variant="description">
              Already running? <PairCommand value="vis-agent gateway pair" isInline /> prints the
              same code again.
            </Text>
          </PairStep>

          <PairStep n={2} title="Copy the link it printed">
            <Text as="p" variant="description">
              Under the QR code the terminal prints one line that starts with{' '}
              <code className="font-mono text-white">vis://gateway</code>. Copy that whole line and
              paste it below.
            </Text>
          </PairStep>

          <PairStep n={3} title="Pair">
            <Text as="p" variant="description">
              Paste the link, or a machine address like{' '}
              <code className="font-mono text-white">10.0.0.5:7890</code> — LAN, Tailscale or a
              Cloudflare tunnel.
            </Text>
            {field}
          </PairStep>
        </ol>
      )}

      {run && (
        <PairingProgress
          run={run}
          secondsLeft={secondsLeft}
          onStop={() => stopRef.current?.abort()}
        />
      )}

      {msg && (
        <div className="mt-3">
          <Alert variant={({ ok: 'success', warn: 'warning', err: 'destructive' } as const)[msg.kind]}>{msg.text}</Alert>
        </div>
      )}
    </div>
  );
}
