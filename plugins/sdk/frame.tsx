import { themeBindings } from './theme';
import { type ComponentType } from 'react';
import { createRoot } from 'react-dom/client';

interface Props<State, Action> {
  state: State;
  busy: boolean;
  dispatch(action: Action): Promise<void>;
}

export function mount<State, Action>(
  View: ComponentType<Props<State, Action>>,
  isState: (value: unknown) => value is State,
  isAction: (value: unknown) => value is Action,
) {
  const root = createRoot(document.getElementById('root')!);
  const pending = new Map<number, { resolve(): void; reject(error: Error): void }>();
  const channel = new MessageChannel();
  const port = channel.port1;
  let sequence = 0;
  function dispatch(action: Action) {
    return new Promise<void>((resolve, reject) => {
      if (!isAction(action)) throw new Error('Invalid app action.');
      const id = ++sequence;
      pending.set(id, { resolve, reject });
      port.postMessage({ kind: 'dispatch', id, action });
    });
  }
  port.onmessage = (event: MessageEvent<
    | { kind: 'render'; state: unknown; busy: boolean; theme: Record<string, string> }
    | { kind: 'result'; id: number; error?: string }
  >) => {
    if (!event.data) return;
    const message = event.data;
    if (message.kind === 'render' && isState(message.state)) {
      for (const { name, key } of themeBindings) {
        const value = message.theme[key];
        if (value) document.documentElement.style.setProperty(name, value);
        else document.documentElement.style.removeProperty(name);
      }
      root.render(<View state={message.state} busy={message.busy} dispatch={dispatch} />);
    } else if (message.kind === 'result') {
      const job = pending.get(message.id);
      pending.delete(message.id);
      if (message.error) job?.reject(new Error(message.error));
      else job?.resolve();
    }
  };
  window.parent.postMessage({ kind: 'ready' }, '*', [channel.port2]);
}
