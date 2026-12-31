import type { JsonValue, PluginInvocation, PluginNetworkResponse, PluginWorkerReply } from 'vis-sdk-ts/contract';

/** Call the current action's approved endpoint once. The gateway owns the URL and credentials. */
export type PluginNetwork = (body?: JsonValue) => Promise<PluginNetworkResponse>;
const unavailable: PluginNetwork = async () => { throw new Error('No network permission for this action.'); };

type Awaitable<T> = T | Promise<T>;
type Guard<T> = (value: unknown) => value is T;
type Invocation<State, Request> = Pick<PluginInvocation, 'id' | 'sid'> & {
  state: State | null;
  request: Request;
};

/** The server owns state changes. The gateway checks and stores each revision. */
export function defineServer<State extends { revision: number }, Request>(definition: {
  initial(): Awaitable<State>;
  isState: Guard<State>;
  isInvocation: Guard<Invocation<State, Request>>;
  handle(state: State, request: Request, sid: PluginInvocation['sid'], network: PluginNetwork): Awaitable<State>;
}) {
  return async (input: unknown, network: PluginNetwork = unavailable): Promise<State> => {
    if (!definition.isInvocation(input)) throw new Error('Invalid plugin request.');
    const state = input.state ?? await definition.initial();
    const next = await definition.handle(state, input.request, input.sid, network);
    if (!definition.isState(next)) throw new Error('Invalid plugin response.');
    return next;
  };
}

type WorkerAction = NonNullable<PluginWorkerReply['action']> & { kind: string };
type Decision<Action extends WorkerAction> =
  | { kind: 'dispatch'; action: Action; result?: never }
  | { kind: 'reply'; result: JsonValue; action?: never };

/** Session tools can reply directly or ask the server to apply one validated action. */
export function defineWorker<Input extends PluginInvocation, Action extends WorkerAction>(definition: {
  isInvocation: Guard<Input>;
  isAction: Guard<Action>;
  handle(input: Input): Awaitable<Decision<Action>>;
}) {
  return async (input: unknown): Promise<Decision<Action>> => {
    if (!definition.isInvocation(input)) throw new Error('Invalid plugin request.');
    const requested = input.request.kind;
    const decision = await definition.handle(input);
    if (decision && Object.keys(decision).length === 2) {
      if (decision.kind === 'dispatch' && requested !== 'read'
        && definition.isAction(decision.action) && requested === decision.action.kind) return decision;
      if (decision.kind === 'reply' && decision.result !== undefined) return decision;
    }
    throw new Error('Invalid worker response.');
  };
}
