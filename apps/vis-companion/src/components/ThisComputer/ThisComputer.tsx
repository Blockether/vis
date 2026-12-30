import type { ReactNode } from 'react';
import { hasEngineUpdate, type EngineTask, type LocalEngine } from '@/lib/local-engine';
import { Button } from '@/components/Button/Button';
import { Spinner } from '@/components/Spinner/Spinner';
import { Text } from '@/components/Text/Text';
import { CircleXIcon } from '@/components/Icons/Icons';

const DOING: Record<EngineTask, string> = {
  install: 'Installing Vis…',
  update: 'Updating Vis…',
  start: 'Starting the gateway…',
};
const STOPPED: Record<EngineTask, string> = {
  install: 'The installation stopped',
  update: 'The update stopped',
  start: 'The gateway did not start',
};
/** How many of the newest log lines a failed task shows. */
const LOG_TAIL = 6;

/** One state: its name, one line about it, and its verbs. Only a task has a mark. */
function Row({
  mark,
  ink = '',
  title,
  note,
  children,
}: {
  mark?: ReactNode;
  ink?: string;
  title: string;
  note?: string;
  children: ReactNode;
}) {
  return (
    <div className="flex flex-wrap items-center gap-x-(--layout-md) gap-y-(--layout-gap)">
      {mark && <span className={`flex w-4 shrink-0 justify-center ${ink}`}>{mark}</span>}
      <span className="min-w-0 flex-1">
        <Text variant="label" className="block [overflow-wrap:anywhere]">
          {title}
        </Text>
        {note && (
          <Text variant="meta" className="mt-(--layout-hairline) block [overflow-wrap:anywhere]">
            {note}
          </Text>
        )}
      </span>
      {children}
    </div>
  );
}

/**
 * VIS ON THIS COMPUTER, for the person who has only the desktop app: one row for the
 * state of the engine and its gateway, with the verb that the state permits.
 *
 * It owns no host call. `lib/local-engine` holds the state and the verbs, so the
 * pairing page and Settings show the same object.
 */
export function ThisComputer({
  engine,
  isChecking = false,
  isCheckFailed = false,
  isUpdateShown = true,
  onInstall,
  onUpdate,
  onStart,
  onStop,
  onCheck,
  onConnect,
}: {
  engine: LocalEngine;
  /** A check for a newer release is in flight. */
  isChecking?: boolean;
  isCheckFailed?: boolean;
  /** Settings shows the update. The pairing page does not. */
  isUpdateShown?: boolean;
  onInstall: () => void;
  onUpdate: () => void;
  onStart: () => void;
  /** Stop the task in progress. */
  onStop: () => void;
  onCheck: () => void;
  /** Pair with the gateway. Present when it runs without a token and is not paired. */
  onConnect?: () => void;
}) {
  if (engine.kind === 'absent') {
    return (
      <Row title="Vis is not installed">
        <Button variant="default" onClick={onInstall}>
          Install
        </Button>
      </Row>
    );
  }

  if (engine.kind === 'working') {
    return (
      <div role="status" aria-live="polite">
        <Row
          mark={<Spinner variant="accent" />}
          title={DOING[engine.task]}
          note={engine.log.at(-1)}
        >
          <Button variant="outline" onClick={onStop}>
            Stop
          </Button>
        </Row>
      </div>
    );
  }

  if (engine.kind === 'failed') {
    const retry = { install: onInstall, update: onUpdate, start: onStart }[engine.task];
    const tail = engine.log.slice(-LOG_TAIL);
    return (
      <div className="space-y-(--layout-md)">
        <Row
          mark={<CircleXIcon />}
          ink="text-err"
          title={STOPPED[engine.task]}
          note={engine.reason}
        >
          <Button variant="default" onClick={retry}>
            Try again
          </Button>
        </Row>
        {tail.length > 0 && (
          <pre
            aria-label="Log"
            className="max-h-40 overflow-y-auto whitespace-pre-wrap border border-edge-strong bg-input px-(--layout-md) py-(--layout-sm) face-app type-caption text-dialog-hint [overflow-wrap:anywhere]"
          >
            {tail.join('\n')}
          </pre>
        )}
      </div>
    );
  }

  const isRunning = engine.kind === 'running';
  const isRelease = engine.track === 'release';
  const hasUpdate = hasEngineUpdate(engine);
  const state = engineStatus(engine, isUpdateShown, !!onConnect, isCheckFailed);
  const version = [`Vis ${engine.version}`, isRelease ? undefined : engine.track, state]
    .filter(Boolean)
    .join(' · ');
  return (
    <Row title="Version" note={version}>
      {!isRunning && (
        <Button variant="default" onClick={onStart}>
          Start
        </Button>
      )}
      {isRunning && onConnect && (
        <Button variant="default" onClick={onConnect}>
          Connect
        </Button>
      )}
      {isUpdateShown &&
        (hasUpdate ? (
          <Button
            variant={isRunning && hasUpdate && !onConnect ? 'default' : 'outline'}
            onClick={onUpdate}
          >
            Update
          </Button>
        ) : (
          <Button variant="meta-picker" onClick={onCheck} disabled={isChecking}>
            {isChecking ? 'Checking…' : 'Check for updates'}
          </Button>
        ))}
    </Row>
  );
}

function engineStatus(
  engine: Extract<LocalEngine, { version: string }>,
  isUpdateShown: boolean,
  canConnect: boolean,
  isCheckFailed: boolean,
) {
  if (engine.kind !== 'running') return 'the gateway does not run';
  if (!isUpdateShown) return canConnect ? undefined : 'the gateway asks for a pairing link';
  const release = engine.track === 'release';
  if (hasEngineUpdate(engine)) return release ? `${engine.latest} is available` : 'a newer build is available';
  if (isCheckFailed) return 'the check for updates got no answer';
  if (engine.latest) return release ? 'the newest release' : 'the newest build';
}
