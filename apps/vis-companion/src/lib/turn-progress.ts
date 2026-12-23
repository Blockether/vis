/**
 * What the running turn does now (`turn.progress`). It never changes a step.
 */
import { eventString } from './session-stream';
import type { TurnProgressPayload } from './wire.generated';
import type { SseEvent } from './types';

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

const positiveInteger = (value: unknown): value is number =>
  typeof value === 'number' && Number.isInteger(value) && value > 0;

function transcriptionFromEvent(event: SseEvent): NonNullable<TurnProgressPayload['transcription']> | undefined {
  const wait = event.transcription;
  if (!wait || !positiveInteger(wait.recording) || !positiveInteger(wait.recordings)) return undefined;
  const percent =
    typeof wait.percent === 'number' && wait.percent >= 0 && wait.percent <= 100 ? wait.percent : undefined;
  return { recording: wait.recording, recordings: wait.recordings, ...(percent === undefined ? {} : { percent }) };
}

function providerWaitFromEvent(event: SseEvent): ProviderWait | undefined {
  const silentMs = event.silent_ms;
  if (typeof silentMs !== 'number' || !Number.isFinite(silentMs)) return undefined;
  const connection = eventString(event, 'connection');
  const deadlineInMs = event.deadline_in_ms;
  return {
    silentMs,
    receivedAt: Date.now(),
    awaitingOutput: event.awaiting_output === true,
    connection: connection === 'alive' || connection === 'silent' ? connection : undefined,
    deadline:
      typeof deadlineInMs === 'number' && Number.isFinite(deadlineInMs)
        ? {
            inMs: deadlineInMs,
            action: eventString(event, 'deadline_action') === 'retry' ? 'retry' : 'timeout',
          }
        : undefined,
  };
}

function finiteNumber(value: unknown): number | undefined {
  return typeof value === 'number' && Number.isFinite(value) ? value : undefined;
}

function blockBusyFromEvent(event: SseEvent, displayLanguage?: string): BlockBusy | undefined {
  const busyMs = finiteNumber(event.busy_ms);
  if (busyMs === undefined) return undefined;
  return {
    busyMs,
    displayLanguage,
    receivedAt: Date.now(),
    cpuPercent: finiteNumber(event.cpu_percent),
    deadlineInMs: finiteNumber(event.deadline_in_ms),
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

function retryFromEvent(event: SseEvent): ProviderRetry {
  return {
    attempt: finiteNumber(event.attempt),
    maxRetries: finiteNumber(event.max_retries),
    delayMs: finiteNumber(event.delay_ms),
    error: (event.error as { message?: string } | undefined)?.message,
  };
}

/** The progress that one `turn.progress` frame reports, if any. */
export function progressFromEvent(event: SseEvent): TurnProgress | undefined {
  const kind = eventString(event, 'progress');
  const displayLanguage = eventString(event, 'display_language') || undefined;
  const wait = kind === 'extension-readiness' ? event.extension_wait : undefined;
  const extensionWait =
    wait &&
    (wait.stage === 'waiting' || wait.stage === 'preparing') &&
    Number.isFinite(wait.started_at) &&
    wait.started_at >= 0
      ? wait
      : undefined;
  // Use the gateway's sampled offset so a clock difference never changes the elapsed time.
  const extensionWaitStartedAt =
    extensionWait && typeof event.ts === 'number'
      ? Date.now() - Math.max(0, event.ts - extensionWait.started_at)
      : extensionWait?.started_at;
  const rawIteration = event.iteration;
  const iteration =
    typeof rawIteration === 'number'
      ? rawIteration
      : typeof rawIteration === 'string' && rawIteration.trim()
        ? Number(rawIteration)
        : undefined;
  return kind
    ? {
        kind,
        iteration: Number.isFinite(iteration) ? iteration : undefined,
        command: eventString(event, 'cmd') || undefined,
        operation: eventString(event, 'op') || undefined,
        label: eventString(event, 'label') || undefined,
        phrase: eventString(event, 'phrase') || undefined,
        model: eventString(event, 'model') || undefined,
        wait: kind === 'provider-wait' ? providerWaitFromEvent(event) : undefined,
        busy: kind === 'running-block' ? blockBusyFromEvent(event, displayLanguage) : undefined,
        displayLanguage,
        extensionWait,
        extensionWaitStartedAt,
        retry: kind === 'provider-retry' ? retryFromEvent(event) : undefined,
        transcription: kind === 'attachment-transcription' ? transcriptionFromEvent(event) : undefined,
      }
    : undefined;
}
