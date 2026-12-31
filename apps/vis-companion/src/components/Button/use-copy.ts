import { useEffect, useRef, useState, type MouseEvent, type ButtonHTMLAttributes } from 'react';

/** Read the injected Capacitor global to avoid loading a plugin. */
function isNativeShell(): boolean {
  const capacitor = (globalThis as { Capacitor?: { isNativePlatform?: () => boolean } }).Capacitor;
  return capacitor?.isNativePlatform?.() === true;
}

/** Clipboard bytes of the declared type, from either a text or a ready blob. */
function clipboardBlob(result: string | Blob, type: string): Blob {
  return typeof result === 'string' ? new Blob([result], { type }) : result;
}

/** Write to the clipboard. Keep this function outside the component for the React Compiler. */
async function writeClipboard(
  value: string | ((signal: AbortSignal) => Promise<string | Blob>),
  type: 'text/plain' | 'image/png',
  label: string,
  signal: AbortSignal,
): Promise<void> {
  if (typeof value === 'string') {
    await navigator.clipboard.writeText(value);
  } else if (type === 'image/png' && isNativeShell()) {
    // Use the plugin to write a picture to the system clipboard from a native WebView.
    const picture = await value(signal);
    signal.throwIfAborted();
    const { copyImage } = await import('@/lib/image-share');
    await copyImage(clipboardBlob(picture, type), label);
  } else {
    if (typeof ClipboardItem !== 'undefined' && navigator.clipboard?.write) {
      // WebKit needs write() during the press, before retained history finishes loading.
      const blob = Promise.resolve().then(async () => {
        const result = await value(signal);
        signal.throwIfAborted();
        return clipboardBlob(result, type);
      });
      const write = async () => navigator.clipboard.write([new ClipboardItem({ [type]: blob })]);
      await Promise.all([blob, write()]);
    } else if (type !== 'text/plain') {
      throw new Error('Image copying is not supported by this browser.');
    } else {
      const result = await value(signal);
      signal.throwIfAborted();
      await navigator.clipboard.writeText(typeof result === 'string' ? result : await result.text());
    }
  }
}

export type ClipboardSource = string | ((signal: AbortSignal) => Promise<string | Blob>);
export type ClipboardFormat = 'text/plain' | 'image/png';

type CopyOptions = Pick<ButtonHTMLAttributes<HTMLButtonElement>, 'onClick' | 'disabled'> & {
  value: ClipboardSource;
  type: ClipboardFormat;
  label: string;
  onError?: (message: string) => void;
};

export function useCopy({ value, type = 'text/plain', label, onClick, onError, disabled }: CopyOptions) {
  const [isCopied, setIsCopied] = useState(false);
  const [isCopying, setIsCopying] = useState(false);
  const [error, setError] = useState('');
  const pending = useRef<AbortController | null>(null);
  const reset = useRef<number | undefined>(undefined);
  useEffect(
    () => () => {
      pending.current?.abort();
      pending.current = null;
      window.clearTimeout(reset.current);
    },
    [],
  );
  async function copy(event: MouseEvent<HTMLButtonElement>) {
    onClick?.(event);
    if (event.defaultPrevented || disabled) return;
    event.preventDefault();
    event.stopPropagation();
    if (pending.current) return;
    const controller = new AbortController();
    pending.current = controller;
    window.clearTimeout(reset.current);
    setIsCopied(false);
    setIsCopying(true);
    setError('');
    onError?.('');
    await writeClipboard(value, type, label, controller.signal).then(
      () => {
        if (controller.signal.aborted) return;
        setIsCopied(true);
        reset.current = window.setTimeout(() => setIsCopied(false), 1_500);
      },
      (cause: unknown) => {
        if (!controller.signal.aborted) {
          const message = cause instanceof Error ? cause.message : 'Clipboard unavailable.';
          setError(message);
          onError?.(message);
          controller.abort();
        }
      },
    );
    if (pending.current === controller) {
      pending.current = null;
      setIsCopying(false);
    }
  }
  return { copy, isCopied, isCopying, error };
}

export function copyStatus({ isCopying, isCopied, error, label, title }: {
  isCopying: boolean;
  isCopied: boolean;
  error: string;
  label: string;
  title: string | undefined;
}) {
  const status = isCopying ? 'copying' : isCopied ? 'copied' : error ? 'error' : 'idle';
  const statusLabel = {
    copying: 'Copying…',
    copied: 'Copied',
    error: 'Copy failed. Try again.',
    idle: label,
  }[status];
  const statusTitle = error || (status === 'idle' ? title ?? label : statusLabel);
  return { status, statusLabel, statusTitle } as const;
}
