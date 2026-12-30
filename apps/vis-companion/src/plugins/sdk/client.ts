import type { GatewayClient } from '../../lib/gateway';
import type { JsonValue, PluginCommand } from '../../lib/wire.generated';

type Payload = NonNullable<PluginCommand['action']>;

export function bindClient<State extends { revision: number }, Action extends Payload, Request extends Payload>(
  manifest: { id: string; title: string },
  isState: (value: unknown) => value is State,
) {
  return (client: GatewayClient) => {
    async function send(command: Omit<PluginCommand, 'id'>, signal?: AbortSignal): Promise<(State & JsonValue) | null> {
      const { installed, state } = await client.plugin({ id: manifest.id, ...command }, signal);
      if (!installed) return null;
      if (!isState(state)) throw new Error('Invalid ' + manifest.title + ' state from gateway.');
      return state;
    }
    return {
      read: (signal?: AbortSignal) => send({ operation: 'read' }, signal),
      install: () => send({ operation: 'install' }),
      uninstall: () => send({ operation: 'uninstall' }),
      dispatch: (revision: number, action: Action) => send({ operation: 'dispatch', revision, action }),
      async worker(request: Request, signal?: AbortSignal): Promise<JsonValue> {
        const state = await send({ operation: 'worker', action: request }, signal);
        if (!state) throw new Error('Install ' + manifest.title + ' on this gateway first.');
        return state;
      },
    };
  };
}
