import { Separator } from '@/components/Separator/Separator';
import { hasHardwarePointer } from '@/lib/pointer';
import { QrScannerView } from '@/components/QrScannerView/QrScannerView';
import { iconSize } from '@/lib/ui/classes';
import { keyed } from '@/lib/keyed';
import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { useSaveStatus } from '@/lib/ui/use-save-status';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { Fragment, Suspense, lazy, useMemo, useEffect, useId, useRef, useState, type ReactNode } from 'react';
import type { GatewayConn } from '@/lib/types';
import { useClock } from '@/lib/clock';
import { GatewayClient, GatewayError } from '@/lib/gateway';
import { Enrollment } from '@/components/Enrollment/Enrollment';
import { isPersonInvitation, type EnrollmentPrompt } from '@/lib/enrollment';
import { parsePairing, parsePairingUrl } from '@/lib/pairing';
import {
  REACH_HINT,
  REACH_LABEL,
  bestAddress,
  hostOf,
  mergeAddresses,
  normalizeGatewayUrl,
  reachOf,
} from '@/lib/endpoints';
import { machineLabel, typedLabel } from '@/lib/fleet';
import { onWake } from '@/lib/wake';
import { warm } from '@/lib/warm';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Input } from '@/components/Input/Input';
import { Item } from '@/components/Item/Item';
import { Spinner } from '@/components/Spinner/Spinner';
import { Text } from '@/components/Text/Text';
import {
  HelpIcon,
  ImageIcon,
  ScanPairingIcon,
  StopIcon,
  ChevronIcon,
  PencilIcon,
  RefreshIcon,
  SortIcon,
  DropdownChevronIcon,
} from '@/components/Icons/Icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuLabel, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { PROBE_TIMEOUT_MS, type GwState, type GwHealth, isFresh } from './fleet-health';

// The QR scanner drags in jsqr (~250 kB of source, a fifth of the launch chunk)
// plus the getUserMedia/canvas plumbing, and it is only ever mounted after an
// explicit tap on "Scan". Keep it out of the launch chunk and warm it on idle
// once these controls are up, so the tap still opens the camera immediately.
const QrImagePicker = lazy(() => import('@/components/QrScanner/QrScanner').then((m) => ({ default: m.QrImagePicker })));
const QrScanner = lazy(() => import('@/components/QrScanner/QrScanner').then((m) => ({ default: m.QrScanner })));

function prefetchScanner() {
  warm(import('@/components/QrScanner/QrScanner'));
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
  const [probeNonce, setProbeNonce] = useState(0);
  const scope = useMemo(() => ({ addressKey, token, probeNonce }), [addressKey, token, probeNonce]);
  const [results, setResults] = useState<{ scope: typeof scope; reach: Record<string, AddressReach> }>();

  // A tailnet address is routable seconds *after* the phone wakes, and a probe
  // taken while the interface was still down would otherwise stay red for as long
  // as the menu is open.
  useEffect(() => onWake(() => setProbeNonce((n) => n + 1)), []);

  useEffect(() => {
    if (!addressKey) return;
    const addresses = addressKey.split(' ');
    let cancelled = false;
    const inFlight = new Set<AbortController>();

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
        if (!cancelled) setResults((current) => ({
          scope,
          reach: { ...(current?.scope === scope ? current.reach : {}), [url]: ok ? 'online' : 'offline' },
        }));
      }),
    );

    return () => {
      cancelled = true;
      for (const ctrl of inFlight) ctrl.abort();
    };
  }, [addressKey, token, scope]);

  return results?.scope === scope ? results.reach : {};
}

/** One address's verdict, in the dot the rest of this app measures reachability in. */
function ReachDot({ state }: { state: AddressReach }) {
  return (
    <span
      aria-hidden="true"
      className={`size-(--status-mark-size) shrink-0 rounded-none ${
        state === 'online'
          ? 'bg-ok'
          : state === 'offline'
            ? 'bg-err'
            : 'animate-pulse bg-dialog-hint motion-reduce:animate-none'
      }`}
    />
  );
}

// An explicit address stays pinned until Automatic picks a reachable route.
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
            isCurrent={url === conn.url}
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
          icon={<SortIcon className="size-(--icon-row)" />}
          onSelect={() =>
            onSelect(bestAddress(urls.filter((url) => reach[url] === 'online')) ?? conn.url, false)
          }
        />
      )}
    </DropdownMenuContent></DropdownMenu>
  );
}

/** These settings live on this device and work while the gateway is offline. */
export function MachineIdentity({ conn, onRename, onSelectAddress }: {
  conn: GatewayConn;
  /** The name THIS DEVICE shows; `undefined` gives the machine its host back. */
  onRename?: (conn: GatewayConn, label: string | undefined) => void | Promise<void>;
  /** Bind the machine to a reachable address. */
  onSelectAddress?: (conn: GatewayConn, url: string, pinned: boolean) => void | Promise<void>;
}) {
  const [draft, setDraft] = useState<string | null>(null);
  const [at, setAt] = useState<MenuPosition | null>(null);
  const rename = useSaveStatus();
  const bind = useSaveStatus();
  const name = machineLabel(conn);
  const editing = draft !== null;
  const bindable = canBind(conn);
  const row = 'flex min-h-(--layout-row) w-full min-w-0 items-center gap-(--layout-gap) px-(--layout-gutter) text-left';

  useEffect(() => {
    if (!editing && !at) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      setDraft(null);
      setAt(null);
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [editing, at]);

  const address = (
    <>
      <Text variant="label">Address<SaveIndicator status={bind.status} label="Address" /></Text>
      <Text variant="setting-value" className="ml-auto truncate">{hostOf(conn.url)}</Text>
      {conn.pinned && <Text variant="meta">(pinned)</Text>}
      {bindable && <DropdownChevronIcon className="size-(--icon-row) text-dialog-hint" />}
    </>
  );

  return (
    <>
      {onRename && (draft === null ? (
        <Button variant="plain" className={row} aria-label={`Rename ${name}`}
          disabled={rename.status === 'saving'} onClick={() => setDraft(typedLabel(conn) ?? '')}>
          <Text variant="label">Name<SaveIndicator status={rename.status} label="Name" /></Text>
          <Text variant="setting-value" className="ml-auto truncate">{typedLabel(conn) || conn.name?.trim() || 'Automatic'}</Text>
          <PencilIcon className="size-(--icon-row) text-dialog-hint" />
        </Button>
      ) : (
        <div className="px-(--layout-gutter) py-(--layout-xs)">
          <FormLabel label="Name" status={(draft.trim() || undefined) !== typedLabel(conn) ? 'dirty' : 'idle'}>
            <Input autoFocus value={draft} aria-label={`Rename ${name}`}
              placeholder={conn.name?.trim() || hostOf(conn.url)}
              autoCapitalize="none" autoCorrect="off"
              onChange={(event) => setDraft(event.target.value)}
              onBlur={() => {
                const next = draft.trim() || undefined;
                setDraft(null);
                if (next !== typedLabel(conn)) void rename.track(() => onRename(conn, next));
              }}
              onKeyDown={(event) => {
                if (event.key === 'Enter') event.currentTarget.blur();
              }}
            />
          </FormLabel>
        </div>
      ))}
      {onSelectAddress && (bindable ? (
        <Button variant="plain" className={row} aria-label="Bind to another address" disabled={bind.status === 'saving'} aria-expanded={!!at}
          onClick={(event) => setAt(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))}>
          {address}
        </Button>
      ) : <div className={row}>{address}</div>)}
      {at && onSelectAddress && (
        <AddressMenu conn={conn} at={at} onDismiss={() => setAt(null)}
          onSelect={(url, pinned) => {
            setAt(null);
            void bind.track(() => onSelectAddress(conn, url, pinned));
          }} />
      )}
    </>
  );
}

/**
 * Paired machines render as one-line rows. A sole online machine's settings stay
 * visible under a static header; fleets disclose each machine independently.
 * Unavailable rows retry their connection, showing progress while checking.
 */
export function MachineRows({
  conns,
  selectedUrl,
  openUrls,
  renderPanel,
  health,
  onPick,
  onRetry,
  renderNavigation,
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
  health: Record<string, GwHealth>;
  onPick?: (conn: GatewayConn) => void;
  /** Recheck only this machine without selecting it or opening settings. */
  onRetry?: (conn: GatewayConn) => void | Promise<void>;
  renderNavigation?: (conn: GatewayConn) => ReactNode;
}) {
  // One id per LIST, so a machine's panel can be named by the row that opens it.
  const listId = useId();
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
    <div>
      {conns.map((conn, index) => {
        const hv = healthView(health[conn.url]);
        const name = machineLabel(conn);

        const isOnline = hv.state === 'online';
        const isChecking = hv.state === 'checking';
        const isStatic = isOnline && Boolean(renderPanel) && (!isFleet || !onPick);
        const isOpen = isOnline && wantsPanel(conn);
        const keepsPanel = kept.has(panelKey(conn));
        const Row = isStatic ? 'div' : Item;
        // The open row and the "you are here" row wear one paper: a list does one of
        // the two, and a machine standing out of it looks the same either way.
        const isMarked = isOpen || conn.url === selectedUrl;
        const panelId = `${listId}-machine-${index}`;
        if (renderNavigation) return <div key={panelKey(conn)}>{renderNavigation(conn)}</div>;
        return (
          <div key={conn.id ?? conn.url} className="min-w-0">
            {/* The paper belongs to the whole row: a machine standing open is one
                slab, and its own settings hang under that slab. */}
            <div className={`min-w-0 ${isMarked ? 'bg-panel-2' : ''}`}>
              <Row
                {...(!isStatic && { selected: isMarked })}
                onClick={
                  isStatic
                    ? undefined
                    : () => {
                        if (isOnline) onPick?.(conn);
                        else if (!isChecking) void onRetry?.(conn);
                      }
                }
                className={
                  isStatic
                    ? 'flex min-h-(--layout-row) min-w-0 items-center gap-(--layout-md) px-(--layout-gutter)'
                    : 'min-w-0 gap-(--layout-md)'
                }
                aria-label={
                  !isOnline
                    ? `${isChecking ? 'Checking' : 'Retry'} connection to ${name}`
                    : undefined
                }
                aria-disabled={isChecking || (!isOnline && !onRetry) || undefined}
                aria-busy={isChecking || undefined}
                aria-expanded={isOnline && renderPanel && !isStatic ? isOpen : undefined}
                aria-controls={isOpen && !isStatic ? panelId : undefined}
              >
                {/* A machine that does not answer says so in its own name: the name takes
                    the state ink, and the state follows it in brackets, as a rank does. */}
                <span
                  className={`flex min-w-0 flex-1 items-center gap-(--layout-gap) ${isOnline || isChecking ? '' : hv.textClass}`}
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
                  {conn.pinned && (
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
                {!isOnline ? (
                  <RefreshIcon isBusy={isChecking} className="size-(--icon-mark) shrink-0 text-dialog-hint" />
                ) : renderPanel && !isStatic ? (
                  <ChevronIcon open={isOpen} className="size-(--icon-row) shrink-0 text-dialog-hint" />
                ) : null}
              </Row>
            </div>
          {renderPanel && (
            <CollapsibleContent
              id={panelId}
              open={isOpen}
              isKept={keepsPanel}
              className={`min-w-0 ${isStatic ? '' : 'settings-expanded'} ${isFleet ? 'border-l border-edge-strong' : ''}`}
            >
              {() => renderPanel(conn)}
            </CollapsibleContent>
          )}
          </div>
        );
      })}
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
      return { note: 'authentication required', textClass: 'text-warn-strong' };
    case 'unreachable':
      return { note: probe.why ?? 'no answer', textClass: 'text-err' };
    default:
      return { note: 'trying\u2026', textClass: 'text-dialog-hint' };
  }
}

// Keep addresses under the header text, past its status mark.
const PROBE_MARK = 'flex w-4 shrink-0 justify-center';
const PROBE_ROW = 'pl-(--layout-nested) pr-(--layout-gutter)';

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
      className="mt-(--layout-md) overflow-hidden bg-panel"
      role="status"
      aria-live="polite"
    >
      <header className="flex items-center gap-(--layout-gap) bg-panel-2 px-(--layout-gutter) py-(--layout-control)">
        <span className={PROBE_MARK}>
          <Spinner variant="accent" />
        </span>
        <span className="min-w-0 flex-1">
          <Text variant="label" className="block truncate">
            Pairing with {run.label}
          </Text>
          <Text variant="meta" className="mt-(--layout-hairline) block">
            Trying {run.candidates.length} {plural} · {settled} of {run.candidates.length} answered
            · up to {secondsLeft}s left
          </Text>
        </span>
        <Button variant="ghost" size="icon" aria-label="Stop" title="Stop" onClick={onStop}>
          <StopIcon className="size-(--icon-action)" />
        </Button>
      </header>
      <ul>
        {run.candidates.map((probe) => {
          const view = candidateView(probe);
          return (
            <li key={probe.url} className={`flex items-baseline gap-(--layout-gap) py-(--layout-sm) ${PROBE_ROW}`}>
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

function PairHelp({ id, open }: { id: string; open: boolean }) {
  return (
    <CollapsibleContent id={id} open={open} className="settings-expanded">
      {() => (
        <div className="space-y-(--layout-sm)">
          <Text as="p" variant="description">On the other machine, run this in the terminal.</Text>
          <PairCommand value="vis-agent gateway pair" />
          <Text as="p" variant="description">If the gateway is stopped, start it with pairing enabled.</Text>
          <PairCommand value="vis-agent gateway start --host 0.0.0.0 --require-token --pair" />
          <Text as="p" variant="description">
            Copy the full vis://gateway link below the QR code. Keep it private.
          </Text>
        </div>
      )}
    </CollapsibleContent>
  );
}

function PairCommand({ value }: { value: string }) {
  return (
    <div className="flex items-center gap-(--layout-md) bg-input px-(--layout-md) py-(--layout-sm)">
      {/* A narrow column wraps the command, and a browser will break a word at the
          hyphen inside `--require-token`; a flag torn in two is a different flag. Each
          word is one unbreakable box, so the line only ever wraps between words. */}
      <code className="min-w-0 flex-1 face-app type-detail text-white">
        {keyed(value.split(' '), (word) => word).map(({ item: word, key }, index) => (
          <Fragment key={key}>
            {index > 0 ? ' ' : null}
            <span className="inline-block">{word}</span>
          </Fragment>
        ))}
      </code>
      <Button copy={value} label="Copy command" size="sm" />
    </div>
  );
}

export type ReviewInvitation = (scan: string, signal: AbortSignal) => Promise<EnrollmentPrompt | null>;

type ConnectionFormProps = {
  onInvite?: ReviewInvitation;
  initialAddress?: string;
  tokenNote?: string;
  onAdd: (conn: GatewayConn, makeActive?: boolean) => Promise<void>;
};

async function verifyInvitation(scan: string, signal: AbortSignal, review?: ReviewInvitation) {
  try {
    const prompt = await review?.(scan, signal);
    if (!signal.aborted && prompt?.mode === 'person') return prompt;
    prompt?.dismiss();
  } catch {
    // A failed invitation never falls back to pairing.
  }
  return null;
}

export function AddMachine(props: ConnectionFormProps) {
  const [invitation, setInvitation] = useState<EnrollmentPrompt | null>(null);
  const channel = useRef<AbortController | null>(null);
  useEffect(() => () => channel.current?.abort(), []);

  async function review(scan: string) {
    channel.current?.abort();
    const ctrl = new AbortController();
    channel.current = ctrl;
    const prompt = await verifyInvitation(scan, ctrl.signal, props.onInvite);
    if (prompt) setInvitation(prompt);
    else ctrl.abort();
    return Boolean(prompt);
  }

  if (!invitation) return <ConnectionForm {...props} review={review} />;
  return <Enrollment prompt={invitation} onClose={() => {
    channel.current?.abort();
    setInvitation(null);
  }} />;
}

async function readClipboardImage(): Promise<Blob | undefined> {
  try {
    for (const item of await navigator.clipboard.read()) {
      const type = item.types.find(value => value.startsWith('image/'));
      if (type) return await item.getType(type);
    }
  } catch {
    // Manual paste and file selection work without clipboard permission.
  }
}

function ConnectionForm({ onAdd, initialAddress = '', tokenNote, onInvite, review }: ConnectionFormProps & {
  review: (scan: string) => Promise<boolean>;
}) {
  const [payload, setPayload] = useState(initialAddress);
  const [token, setToken] = useState('');
  const tokenHasAddress = useRef(false);
  const [msg, setMsg] = useState<{ kind: 'ok' | 'warn' | 'err'; text: string } | null>(null);
  const [busy, setBusy] = useState(false);
  const helpId = useId();
  const tokenHint = useId();
  const cameraHint = useId();
  const imageHint = useId();
  const [helpOpen, setHelpOpen] = useState(false);
  const [scan, setScan] = useState<File | Promise<Blob | undefined> | 'camera'>();
  const [run, setRun] = useState<PairRun | null>(null);
  // The countdown's clock. A stated deadline that does not move is a label, not
  // a report, so this ticks only while a run is live and stops with it.
  const now = useClock(run !== null);
  const stopRef = useRef<AbortController | null>(null);

  // Nothing may keep probing for a surface that is gone: leaving the dialog
  // mid-pair aborted nothing and the panel's timer went on ticking.
  useEffect(() => () => stopRef.current?.abort(), []);

  // Warm the scanner chunk once these controls are idle. Whoever is here is one
  // tap away from "Scan", and the fetch is off the launch critical path.
  useEffect(() => {
    const ric = window.requestIdleCallback;
    if (typeof ric !== 'function') {
      const id = window.setTimeout(prefetchScanner, 1200);
      return () => window.clearTimeout(id);
    }
    const handle = ric(prefetchScanner, { timeout: 3000 });
    return () => window.cancelIdleCallback?.(handle);
  }, []);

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
          text: conn.token
            ? `${hostOf(conn.url)} rejected the token. Enter a new token or pairing link.`
            : `${hostOf(conn.url)} requires a bearer token. Enter one or paste a pairing link.`,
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
  const person = isPersonInvitation(payload);
  const link = parsePairingUrl(payload);
  const address = link ? null : normalizeGatewayUrl(payload);
  const asksToken = !link && !person;
  const showNote = tokenNote && asksToken && payload.trim() === initialAddress;

  function checkInvitation(scan: string) {
    setPayload('');
    setToken('');
    setMsg(null);
    setBusy(true);
    const unavailable = () => setMsg({ kind: 'err', text: onInvite
      ? 'Could not verify the invitation. Ask for a new one.'
      : 'This Companion cannot accept person invitations yet.' });
    return review(scan).then(verified => {
      if (!verified) unavailable();
    }, unavailable).finally(() => setBusy(false));
  }

  async function add() {
    if (busy) return;
    if (person) return checkInvitation(payload);
    if (link) {
      await tryConn(link);
      return;
    }
    if (!address) {
      setMsg({
        kind: 'err',
        text: 'Enter a valid pairing link or machine address.',
      });
      return;
    }
    await tryConn({ url: address, token: token.trim() || undefined, label: hostOf(address) });
  }

  const action = person ? 'Review invitation' : 'Connect';
  const secondsLeft = run
    ? Math.max(
        0,
        Math.ceil((run.startedAt + PROBE_TIMEOUT_MS - Math.max(now, run.startedAt)) / 1000),
      )
    : 0;

  const cancelScan = () => setScan(undefined);
  function handleQr(raw: string) {
    setScan(undefined);
    if (isPersonInvitation(raw)) {
      void checkInvitation(raw);
      return;
    }
    const conn = parsePairing(raw);
    if (!conn) {
      setMsg({ kind: 'err', text: 'QR is not a Vis pairing code' });
      return;
    }
    void tryConn(conn);
  }
  if (scan) return (
    <Suspense fallback={scan === 'camera'
      ? <QrScannerView phase="opening" onCancel={cancelScan} />
      : <Spinner />}>
      {scan === 'camera'
        ? <QrScanner onResult={handleQr} onCancel={cancelScan} />
        : <QrImagePicker initialImage={scan} onResult={handleQr} onCancel={cancelScan} />}
    </Suspense>
  );

  return (
    <div className="@container min-w-0"
      onPaste={event => {
        const image = Array.from(event.clipboardData.files ?? []).find(item => item.type.startsWith('image/'));
        if (!image) return;
        event.preventDefault();
        if (!busy) setScan(image);
      }}
      onDragOver={event => {
        if (event.dataTransfer.types.includes('Files')) event.preventDefault();
      }}
      onDrop={event => {
        if (!event.dataTransfer.files.length) return;
        event.preventDefault();
        const image = Array.from(event.dataTransfer.files).find(item => item.type.startsWith('image/'));
        if (image && !busy) setScan(image);
      }}>
      <form onSubmit={(event) => {
        event.preventDefault();
        void add();
      }}>
        {initialAddress && (
          <p className="mb-(--layout-gap) type-transcript text-dialog-hint">
            Enter a bearer token or paste a pairing link in the address field.{showNote && <sup aria-hidden="true">*</sup>}
          </p>
        )}
        <Input
          actionOutside
          inputClassName="border border-field-edge focus:border-accent-edge"
          action={(
            <Button
              variant="ghost"
              size="icon"
              type="button"
              aria-label="How to get a pairing link"
              title="How to get a pairing link"
              aria-expanded={helpOpen}
              aria-controls={helpId}
              onClick={() => setHelpOpen(!helpOpen)}
            >
              <HelpIcon className="size-(--icon-action)" />
            </Button>
          )}
          required
          autoFocus={!initialAddress && hasHardwarePointer()}
          aria-label="Pairing link or machine address"
          placeholder={onInvite ? 'Invitation, pairing link or address' : 'Link or address'}
          disabled={busy}
          value={payload}
          onChange={(event) => {
            const next = event.target.value;
            setPayload(next);
            if (tokenHasAddress.current || !next.trim() || parsePairingUrl(next) || isPersonInvitation(next)) setToken('');
          }}
          onBlur={() => {
            if (payload.trim()) tokenHasAddress.current = true;
          }}
          autoCapitalize="none"
          autoCorrect="off"
        />
        {asksToken && (
          <Input
            className="mt-(--layout-input-gap)"
            actionOutside
            inputClassName="border border-field-edge focus:border-accent-edge"
            type="password"
            autoComplete="off"
            aria-label="Bearer token"
            aria-describedby={showNote ? tokenHint : undefined}
            disabled={busy}
            placeholder="Bearer token"
            value={token}
            onChange={(event) => {
              tokenHasAddress.current = Boolean(payload.trim());
              setToken(event.target.value);
            }}
            autoCapitalize="none"
            autoCorrect="off"
          />
        )}

        <Button className="mt-(--layout-md)" type="submit" nativeClick disabled={busy}>
          {busy ? 'Connecting…' : action}
        </Button>
        {showNote && (
          <p id={tokenHint} className="mt-(--layout-md) type-caption italic text-dialog-hint">
            <span aria-hidden="true">* </span>{tokenNote}
          </p>
        )}
      </form>
      {run && (
        <PairingProgress
          run={run}
          secondsLeft={secondsLeft}
          onStop={() => stopRef.current?.abort()}
        />
      )}

      {msg && (
        <div className="mt-(--layout-md)">
          <Alert variant={({ ok: 'success', warn: 'warning', err: 'destructive' } as const)[msg.kind]}>{msg.text}</Alert>
        </div>
      )}
      <PairHelp id={helpId} open={helpOpen} />
      <ConnectionSeparator />
      <div className="flex flex-col items-start gap-(--layout-sm) type-transcript text-dialog-hint">
        <p id={cameraHint}>Use your camera to scan the pairing code on another device.</p>
        <Button type="button" aria-describedby={cameraHint} className="inline-flex items-center gap-(--layout-gap)"
          onClick={() => setScan('camera')} disabled={busy}>
          <ScanPairingIcon className={iconSize.action} />
          Scan QR Code
        </Button>
      </div>
      <ConnectionSeparator />
      <div className="flex flex-col items-start gap-(--layout-sm) type-transcript text-dialog-hint">
        <p id={imageHint}>Vis checks your clipboard for a QR screenshot. You can also drop or choose an image.</p>
        <Button nativeClick type="button" aria-describedby={imageHint} className="inline-flex items-center gap-(--layout-gap)"
          onClick={() => setScan(readClipboardImage())} disabled={busy}>
          <ImageIcon className={iconSize.action} />
          Paste or Drop Image
        </Button>
      </div>
    </div>
  );
}

function ConnectionSeparator() {
  return (
    <div className="my-(--layout-lg) flex items-center gap-(--layout-md) type-navigation-detail text-dialog-hint">
      <Separator orientation="horizontal" decorative className="flex-1" />
      or
      <Separator orientation="horizontal" decorative className="flex-1" />
    </div>
  );
}
