/** A trusted package is compiled into the gateway. The host owns storage and revision checks. */
export function definePlugin<
  const Manifest extends { id: string },
  State extends { revision: number },
  Action,
  Request,
>(definition: {
  manifest: Manifest;
  initial(): State;
  reduce(state: State, action: Action): State;
  worker(state: State, request: Request): State;
  isState(value: unknown): value is State;
  isAction(value: unknown): value is Action;
  isRequest(value: unknown): value is Request;
  isInvocation(value: unknown): value is { id: Manifest['id']; state: State | null; request: Request };
}) {
  return {
    ...definition,
    invoke(input: unknown): State {
      if (!definition.isInvocation(input)) throw new Error('Invalid plugin request.');
      const current = input.state ?? definition.initial();
      const next = definition.worker(current, input.request);
      if (!definition.isState(next)) throw new Error('Invalid plugin response.');
      return next;
    },
  };
}
