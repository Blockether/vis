/**
 * The Save and Send state of an app attachment.
 *
 * A Save is a `draft` or `change` action. A Send is a `submit` action. The surface
 * shows `saved` only after the host acknowledges the action with a new `seq`.
 */

import { GatewayError } from './gateway';
import { record } from './unchecked';
import { randomUuid } from './uuid';
import type { ViewOutcome, ViewSubmission } from './wire.generated';

/** Every state that a Save or a Send can show. CLOSED. */
export const APP_ACTION_STATUSES = [
  'idle',
  'saving',
  'saved',
  'offline',
  'conflict',
  'stale',
  'closed',
  'invalid',
  'unbound',
  'disconnected',
  'failed',
] as const;

export type AppActionStatus = (typeof APP_ACTION_STATUSES)[number];

export interface AppActionResult {
  status: AppActionStatus;
  /** The host state version after the action, or the current version of a conflict. */
  seq?: number;
  /** The current diff revision of a `stale` refusal. */
  revision?: string;
  /** The thread that a `draft` saved into. */
  threadId?: string;
  /** The receipt of an accepted Send. */
  submission?: ViewSubmission;
  errors?: Record<string, string>;
  message?: string;
}

/** The short words that each state shows next to its control. */
export const APP_ACTION_WORDS: Record<AppActionStatus, string> = {
  idle: '',
  saving: 'Saving',
  saved: 'Saved',
  offline: 'Offline',
  conflict: 'Changed elsewhere',
  stale: 'New revision',
  closed: 'Closed',
  invalid: 'Not valid',
  unbound: 'No such key',
  disconnected: 'Disconnected',
  failed: 'Failed',
};

/** True for a state that a retry of the same action can clear. */
export function isRetryable(status: AppActionStatus): boolean {
  return status === 'offline' || status === 'failed';
}

type Refusal = Pick<ViewOutcome, 'reason' | 'seq' | 'revision' | 'errors'>;

function refusal({ reason, seq, revision, errors }: Refusal): AppActionResult {
  switch (reason) {
    case 'conflict':
      return { status: 'conflict', ...(seq === undefined ? {} : { seq }) };
    case 'stale_revision':
      return {
        status: 'stale',
        ...(seq === undefined ? {} : { seq }),
        ...(revision ? { revision } : {}),
      };
    case 'closed':
      return { status: 'closed' };
    case 'unbound':
      return { status: 'unbound' };
    // The owner is gone, such as after a restart: the app is read only until it comes back.
    case 'disconnected':
      return { status: 'disconnected' };
    case 'invalid':
      return { status: 'invalid', ...(errors ? { errors } : {}) };
    default:
      return { status: 'failed', message: reason ?? 'The app refused the action.' };
  }
}

/** A refusal in the body of a failed request. Another server between the app and the gateway can send any body. */
function isRefusal(body: unknown): body is Refusal {
  return typeof record<Refusal>(body)?.reason === 'string';
}

/** The state that one host answer puts a Save or a Send in. */
export function settleAppAction(outcome: ViewOutcome): AppActionResult {
  if (!outcome.is_accepted) return refusal(outcome);
  return {
    status: 'saved',
    ...(outcome.seq === undefined ? {} : { seq: outcome.seq }),
    ...(outcome.thread_id ? { threadId: outcome.thread_id } : {}),
    ...(outcome.submission ? { submission: outcome.submission } : {}),
  };
}

/** The state that a failed request puts a Save or a Send in. */
export function failAppAction(error: unknown): AppActionResult {
  if (error instanceof GatewayError) {
    if (error.status === 0) return { status: 'offline', message: error.message };
    if (isRefusal(error.body)) return refusal(error.body);
    return { status: 'failed', message: error.message };
  }
  return { status: 'failed', message: error instanceof Error ? error.message : String(error) };
}

/** Send one action and read its answer or its failure as a state. */
export async function runAppAction(
  send: () => Promise<ViewOutcome>,
): Promise<AppActionResult> {
  try {
    return settleAppAction(await send());
  } catch (error) {
    return failAppAction(error);
  }
}

/**
 * The idempotency key of each Send.
 *
 * A retry after an offline or failed attempt reuses the key, so the host answers
 * the same receipt. An accepted Send or a refusal frees the key for the next Send.
 */
export class SendKeys {
  private pending: string | undefined;
  private readonly make: () => string;

  constructor(make: () => string = randomUuid) {
    this.make = make;
  }

  /** The key for the next attempt. */
  next(): string {
    this.pending ??= this.make();
    return this.pending;
  }

  /** Read the result of the attempt that used the current key. */
  settle(result: AppActionResult): void {
    if (!isRetryable(result.status)) this.pending = undefined;
  }

  /** The key that waits for a retry, if any. */
  get current(): string | undefined {
    return this.pending;
  }
}
