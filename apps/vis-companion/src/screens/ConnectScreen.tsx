import type { ReactNode } from 'react';
import type { GatewayConn } from '../lib/types';
import { Alert } from '@/components/ui/alert';
import { CloseButton } from '@/components/ui/button';
import { AddMachine, MachineRows, useFleetHealth } from '../components/Machines';
import { ThisComputer } from '../components/ThisComputer';
import {
  ENGINE_VERBS,
  connectEngine,
  isLocalPaired,
  useLocalEngine,
} from '../lib/local-engine';

interface Props {
  conns: GatewayConn[];
  active: GatewayConn | null;
  primary: GatewayConn | null;
  onAdd: (conn: GatewayConn, makeActive?: boolean) => Promise<void>;
  onSettings: () => void;
  /** Why the active gateway was dropped, when it stopped answering. */
  offlineError?: string | null;
  /** Retry the active gateway and go back to sessions if it answers. */
  onRetry?: () => void;
  /** A message for the reader, such as why a web launch did not connect. */
  notice?: string | null;
  onDismissNotice?: () => void;
  /**
   * Leave the pairing screen. There is no tab bar to walk back through any more:
   * the app bar's cog opens the same machines and the same pairing controls inside
   * Settings, so this screen is what is left when there is nothing to go back TO.
   * Absent while nothing is paired — then this screen IS the app.
   */
  onClose?: () => void;
}

/**
 * The one heading this page has, twice: a name, a rule that runs to the frame's far
 * edge, and — for the list that can be left — the way out standing on that rule. The
 * machines used to wear a dialog's title band and drop shadow here, on a page, one
 * hairline above a section that wore this; one page, one kind of heading.
 */
function PageHeading({ title, children }: { title: string; children?: ReactNode }) {
  return (
    <div className="mb-3 flex items-center gap-3">
      <h2 className="font-mono text-body font-black uppercase tracking-[0.12em] text-white">
        {title}
      </h2>
      <span className="h-px flex-1 bg-edge-strong" />
      {children}
    </div>
  );
}

/**
 * THE SCREEN FOR A DEVICE WITH NOWHERE TO GO: nothing paired yet, or the machine
 * it was using stopped answering.
 *
 * It owns no controls of its own. The list and the two ways to pair are
 * `components/Machines`, shared with the cog's Settings dialog, so setting a
 * machine up is the same object wherever it is done — this screen is only the
 * page those pieces stand on when there is no session list to stand beside.
 */
export function ConnectScreen({
  conns,
  active,
  primary,
  onAdd,
  onSettings,
  offlineError,
  onRetry,
  notice,
  onDismissNotice,
  onClose,
}: Props) {
  const { health, retry } = useFleetHealth(conns, {
    url: active?.url ?? null,
    onRecovered: offlineError ? onRetry : undefined,
  });
  const { engine, isGatewayOpen, gatewayId } = useLocalEngine();
  const isLocalShown =
    engine !== null && !(engine.kind === 'running' && isLocalPaired(conns, gatewayId));

  return (
    <div className="mx-auto w-full max-w-[1400px] space-y-8 px-[max(0.75rem,env(safe-area-inset-left))] pb-[max(2rem,env(safe-area-inset-bottom))] pr-[max(0.75rem,env(safe-area-inset-right))] pt-4 transition-[opacity,translate] duration-300 ease-[cubic-bezier(0.22,0.61,0.36,1)] starting:translate-y-1.5 starting:opacity-0 motion-reduce:transition-none sm:space-y-8 sm:px-6 sm:py-6">
      {notice && (
        <Alert
          variant="destructive"
          dismiss={onDismissNotice ? { label: 'Dismiss', onClick: onDismissNotice } : undefined}
        >
          {notice}
        </Alert>
      )}
      {conns.length > 0 && (
        <section>
          <PageHeading title="Machines">
            {onClose && <CloseButton aria-label="Close machines" size="sm" onClick={onClose} />}
          </PageHeading>
          <div className="border border-edge-strong bg-panel">
            <MachineRows
              conns={conns}
              selectedUrl={active?.url}
              primaryUrl={primary?.url}
              health={health}
              onPick={() => onSettings()}
              onRetry={retry}
              actionLabel="Settings"
            />
          </div>
        </section>
      )}

      {/* Only the desktop app has this state. A paired gateway that runs is a machine above. */}
      {engine && isLocalShown && (
        <section>
          <PageHeading title="This computer" />
          <div className="border border-edge-strong bg-panel p-4 sm:p-5">
            <ThisComputer
              engine={engine}
              isUpdateShown={false}
              {...ENGINE_VERBS}
              onConnect={isGatewayOpen ? connectEngine : undefined}
            />
          </div>
        </section>
      )}

      {/* No entry transition of its own: this screen already fades in as ONE
          surface (the container above). A nested @starting-style fade multiplies
          with the parent's, and the two cards read as a flicker inside a page
          that is itself still fading in. */}
      <section>
        <PageHeading title="Add a machine" />
        {/* The same plane the machines stand on: a heading, then ONE edge around what it
            heads. Bare on the page, the steps had no visible end and no visible start. */}
        <div className="border border-edge-strong bg-panel p-4 sm:p-5">
          <AddMachine onAdd={onAdd} />
        </div>
      </section>
    </div>
  );
}
