import { useCallback, useEffect, useRef, useState, type Dispatch, type RefObject, type SetStateAction } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { RuntimeDescriptor } from '../lib/types';

export type RuntimeChoice = { runtimeId?: string };

/** The open question: the runtimes to offer and how the answer reaches the create. */
export type RuntimeQuestion = {
  options: RuntimeDescriptor[];
  finish: (choice: RuntimeChoice | null) => void;
};

/**
 * Ask which runtime a new session uses. Python alone needs no question. It lives
 * outside the hook, because the compiler does not optimise a `try` with `finally`.
 */
async function askRuntime(
  client: GatewayClient,
  request: AbortController,
  pending: RefObject<AbortController | null>,
  setQuestion: Dispatch<SetStateAction<RuntimeQuestion | null>>,
): Promise<RuntimeChoice | null> {
  try {
    const options = await client.availableRuntimes(request.signal);
    if (request.signal.aborted) return null;
    if (options === null || (options.length === 1 && options[0].id === 'python')) return {};
    if (options.length === 0) throw new Error('No session runtimes are available.');
    const sorted = [...options].sort((a, b) =>
      Number(b.id === 'python') - Number(a.id === 'python') || a.display_name.localeCompare(b.display_name),
    );
    return await new Promise<RuntimeChoice | null>((resolve) => {
      request.signal.addEventListener('abort', () => resolve(null), { once: true });
      setQuestion({ options: sorted, finish: resolve });
    });
  } catch (error) {
    if (request.signal.aborted) return null;
    throw error;
  } finally {
    pending.current = null;
    if (!request.signal.aborted) setQuestion(null);
  }
}

/** Ask before a create when the gateway offers an alternative to Python. */
export function useSessionRuntimePicker() {
  const pending = useRef<AbortController | null>(null);
  const [question, setQuestion] = useState<RuntimeQuestion | null>(null);
  useEffect(() => () => pending.current?.abort(), []);

  const chooseRuntime = useCallback((client: GatewayClient): Promise<RuntimeChoice | null> => {
    if (pending.current) return Promise.resolve(null);
    const request = new AbortController();
    pending.current = request;
    return askRuntime(client, request, pending, setQuestion);
  }, []);

  return { chooseRuntime, runtimeQuestion: question };
}
