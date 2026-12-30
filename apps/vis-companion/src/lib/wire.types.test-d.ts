import type { EventOf } from './types';
import type { EmptyObject, PromptAuditAuditorRequest, SessionDeletedPayload } from './wire.generated';

type Assignable<Value, Target> = Value extends Target ? true : false;
type Accept<T extends true> = T;
type Reject<T extends false> = T;

type EmptyPayload = EmptyObject | PromptAuditAuditorRequest | SessionDeletedPayload;
type NoFields = Record<never, never>;
type InvalidEmptyObject =
  | { extra: string }
  | { extra: undefined }
  | { [key: symbol]: number }
  | []
  | (() => void)
  | string
  | null;

export type EmptyPayloadAcceptsEmptyObject = Accept<
  | Assignable<NoFields, EmptyObject>
  | Assignable<NoFields, PromptAuditAuditorRequest>
  | Assignable<NoFields, SessionDeletedPayload>
>;

export type EmptyPayloadRejectsOtherValues = Reject<Assignable<InvalidEmptyObject, EmptyPayload>>;

export type EmptyPayloadPreservesEventEnvelope = Accept<
  Assignable<{ type: 'session.deleted'; session_id: string; seq: number }, EventOf<'session.deleted'>>
>;
