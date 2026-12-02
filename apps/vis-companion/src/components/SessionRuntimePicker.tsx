import { useCallback, useEffect, useRef, useState } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { RuntimeDescriptor } from '../lib/types';
import { Button, DialogFrame, Modal } from './ui';

type Choice = { runtimeId?: string };

/** Ask before a create when the gateway offers an alternative to Python. */
export function useSessionRuntimePicker(within: 'app' | 'session' = 'app') {
  const pending = useRef<AbortController | null>(null);
  const [picker, setPicker] = useState<{
    options: RuntimeDescriptor[];
    finish: (choice: Choice | null) => void;
  } | null>(null);
  useEffect(() => () => pending.current?.abort(), []);

  const chooseRuntime = useCallback(async (client: GatewayClient): Promise<Choice | null> => {
    if (pending.current) return null;
    const request = new AbortController();
    pending.current = request;
    try {
      const options = await client.availableRuntimes(request.signal);
      if (request.signal.aborted) return null;
      if (options === null || (options.length === 1 && options[0].id === 'python')) return {};
      if (options.length === 0) throw new Error('No session runtimes are available.');
      const sorted = [...options].sort((a, b) =>
        Number(b.id === 'python') - Number(a.id === 'python') || a.display_name.localeCompare(b.display_name),
      );
      return await new Promise<Choice | null>((resolve) => {
        request.signal.addEventListener('abort', () => resolve(null), { once: true });
        setPicker({ options: sorted, finish: resolve });
      });
    } catch (error) {
      if (request.signal.aborted) return null;
      throw error;
    } finally {
      pending.current = null;
      if (!request.signal.aborted) setPicker(null);
    }
  }, []);

  const close = () => picker?.finish(null);
  const runtimePicker = picker && (
    <Modal onDismiss={close} size="fit" within={within}>
      <DialogFrame title="Choose a session runtime" onClose={close} manageFocus>
        <div className="flex flex-col gap-2 p-3">
          {picker.options.map((runtime) => (
            <Button key={runtime.id} onClick={() => picker.finish({ runtimeId: runtime.id })}>
              {runtime.display_name}
            </Button>
          ))}
        </div>
      </DialogFrame>
    </Modal>
  );
  return { chooseRuntime, runtimePicker };
}
