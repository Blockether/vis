/**
 * What the running turn does now (`turn.progress`). It never changes a step.
 */
import type { TurnProgressPayload } from './wire.generated';

export interface ProviderRetry {
  attempt?: number;
  maxRetries?: number;
  delayMs?: number;
  error?: string;
}

/**
 * The silence of the model in one provider attempt (`provider-wait` progress).
 * Both clocks move on from `receivedAt`, so the line stays live between two notices.
 */
export interface ProviderWait {
  /** Model silence when the gateway sent the notice. */
  silentMs: number;
  /** Device clock when the notice arrived. */
  receivedAt: number;
  /** True while this attempt has sent no output. */
  awaitingOutput: boolean;
  /** `alive` while stream events still arrive; `silent` when nothing arrives. */
  connection?: 'alive' | 'silent';
  /** When Svar re-sends the request (`retry`) or ends the call (`timeout`). */
  deadline?: { inMs: number; action: 'retry' | 'timeout' };
}

/** A code block that runs without a tool call. */
export interface BlockBusy {
  displayLanguage?: string;
  /** Time since the last tool call of the block when the notice arrived. */
  busyMs: number;
  /** Device clock when the notice arrived; the clocks move from here. */
  receivedAt: number;
  /** CPU use of the worker and its child processes since the last notice, when known. */
  cpuPercent?: number;
  /** Time until Vis stops the block. */
  deadlineInMs?: number;
}

export interface TurnProgress {
  kind: string;
  iteration?: number;
  command?: string;
  operation?: string;
  label?: string;
  /** The host-authored ticker sentence for a tool whose private op/id is opaque. */
  phrase?: string;
  /** The router-resolved model while a provider call is in flight. */
  model?: string;
  /** The silence of the model while `kind` is `provider-wait`. */
  wait?: ProviderWait;
  /** The busy code block while `kind` is `running-block`; absent when the notice ends. */
  busy?: BlockBusy;
  /** Runtime language label for a running code block. */
  displayLanguage?: string;
  /** A provider retry (`provider-retry`): the next attempt and why it is needed. */
  retry?: ProviderRetry;
  /** Readiness before the first live iteration. */
  extensionWait?: NonNullable<TurnProgressPayload['extension_wait']>;
  /** Readiness start on the device clock. */
  extensionWaitStartedAt?: number;
  /** The recording the turn waits on while `kind` is `attachment-transcription`. */
  transcription?: NonNullable<TurnProgressPayload['transcription']>;
}

/** What `turn.progress` says. `ts` is the gateway time of the frame. */
type ProgressFrame = TurnProgressPayload & { ts?: number };

function providerWaitFromEvent(event: ProgressFrame): ProviderWait | undefined {
  if (event.silent_ms === undefined) return undefined;
  return {
    silentMs: event.silent_ms,
    receivedAt: Date.now(),
    awaitingOutput: event.awaiting_output === true,
    connection: event.connection,
    deadline: event.deadline_in_ms === undefined
      ? undefined
      : { inMs: event.deadline_in_ms, action: event.deadline_action ?? 'timeout' },
  };
}

function blockBusyFromEvent(event: ProgressFrame): BlockBusy | undefined {
  if (event.busy_ms === undefined) return undefined;
  return {
    busyMs: event.busy_ms,
    displayLanguage: event.display_language,
    receivedAt: Date.now(),
    cpuPercent: event.cpu_percent,
    deadlineInMs: event.deadline_in_ms,
  };
}

/** `25s` or `3m 5s`: whole seconds, because the shared clock moves once a second. */
export function waitClock(ms: number): string {
  const seconds = Math.floor(Math.max(0, ms) / 1_000);
  return seconds < 60 ? `${seconds}s` : `${Math.floor(seconds / 60)}m ${seconds % 60}s`;
}

/** The line under the ticker: `No response for 25s · connection alive · retry in 3m 35s`. */
export function providerWaitDetail(wait: ProviderWait, now: number): string {
  const passed = Math.max(0, now - wait.receivedAt);
  const silence = waitClock(wait.silentMs + passed);
  const parts = [`${wait.awaitingOutput ? 'No response' : 'No new output'} for ${silence}`];
  if (wait.connection) parts.push(`connection ${wait.connection}`);
  if (wait.deadline) {
    parts.push(`${wait.deadline.action} in ${waitClock(wait.deadline.inMs - passed)}`);
  }
  return parts.join(' · ');
}

/**
 * Show elapsed time, CPU use and the time limit. Zero CPU use means the block is waiting.
 */
export function blockBusyDetail(busy: BlockBusy, now: number): string {
  const passed = Math.max(0, now - busy.receivedAt);
  const parts = [`No tool call for ${waitClock(busy.busyMs + passed)}`];
  if (busy.cpuPercent !== undefined) {
    const cpu = Math.round(busy.cpuPercent);
    const label = busy.displayLanguage || 'Runtime';
    parts.push(cpu === 0 ? `${label} is waiting` : `${label} CPU ${cpu}%`);
  }
  if (busy.deadlineInMs !== undefined) {
    parts.push(`stops in ${waitClock(busy.deadlineInMs - passed)}`);
  }
  return parts.join(' · ');
}

/** The progress that one `turn.progress` frame reports. */
export function progressFromEvent(event: ProgressFrame): TurnProgress {
  const kind = event.progress;
  const extensionWait = kind === 'extension-readiness' ? event.extension_wait : undefined;
  return {
    kind,
    iteration: event.iteration,
    command: event.cmd,
    operation: event.op,
    label: event.label,
    phrase: event.phrase,
    model: event.model,
    wait: kind === 'provider-wait' ? providerWaitFromEvent(event) : undefined,
    busy: kind === 'running-block' ? blockBusyFromEvent(event) : undefined,
    displayLanguage: event.display_language,
    extensionWait,
    // Use the gateway's sampled offset so a clock difference never changes the elapsed time.
    extensionWaitStartedAt: extensionWait && event.ts !== undefined
      ? Date.now() - Math.max(0, event.ts - extensionWait.started_at)
      : extensionWait?.started_at,
    retry: kind === 'provider-retry'
      ? {
          attempt: event.attempt,
          maxRetries: event.max_retries,
          delayMs: event.delay_ms,
          error: event.error?.message,
        }
      : undefined,
    transcription: kind === 'attachment-transcription' ? event.transcription : undefined,
  };
}
