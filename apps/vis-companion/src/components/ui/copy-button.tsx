import {
  useEffect,
  useRef,
  useState,
  type MouseEvent,
  type ReactNode,
} from 'react';
import { useTapPress } from '../../lib/use-tap-press';
import { AlertIcon, CheckIcon, CopyIcon, ImageIcon } from '../icons';
import { IconButton } from './button';
import { iconControlClass } from './classes';
import { Spinner } from './spinner';

/** A Capacitor app, not a browser: read off the injected global so no plugin loads here. */
function isNativeShell(): boolean {
  const capacitor = (globalThis as { Capacitor?: { isNativePlatform?: () => boolean } }).Capacitor;
  return capacitor?.isNativePlatform?.() === true;
}

/** Clipboard bytes of the declared type, from either a text or a ready blob. */
function clipboardBlob(result: string | Blob, type: string): Blob {
  return typeof result === 'string' ? new Blob([result], { type }) : result;
}

/** Puts `value` on the clipboard; throws when the browser cannot. Outside the component, so the compiler memoizes `CopyChip`. */
async function writeClipboard(
  value: string | ((signal: AbortSignal) => Promise<string | Blob>),
  type: 'text/plain' | 'image/png',
  label: string,
  signal: AbortSignal,
): Promise<void> {
  if (typeof value === 'string') {
    await navigator.clipboard.writeText(value);
  } else if (type === 'image/png' && isNativeShell()) {
    // A native WebView cannot put a picture on the system clipboard; the plugin can.
    const picture = await value(signal);
    signal.throwIfAborted();
    const { copyImage } = await import('../../lib/image-share');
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

/**
 * Copies a value without activating the surrounding header or disclosure.
 * Without children, uses the app's quiet icon button and a checkmark on success.
 * Children retain a visible value, such as a session id.
 */
export function CopyChip({
  value,
  type = 'text/plain',
  label,
  title,
  onError,
  density = 'default',
  edge = false,
  className = '',
  children,
}: {
  /** Text to copy, or a lazy source cancelled when the control unmounts. */
  value: string | ((signal: AbortSignal) => Promise<string | Blob>);
  /** What lands on the clipboard: text, or a PNG picture from a lazy source. */
  type?: 'text/plain' | 'image/png';
  /** What the control is called: "Copy code", "Copy session id". */
  label: string;
  /** Hover text, when there is more to say than the label — the full id. */
  title?: string;
  /** Show copy failures beside the owning content; an empty message clears the previous failure. */
  onError?: (message: string) => void;
  /**
   * Both contexts share the 32px touch / 28px pointer face and 44px touch reach.
   * `compact` joins screen-header chrome; the default labels a value on a card.
   */
  density?: 'default' | 'compact';
  /** Execution-band copy: fixed trailing inset, with touch reach into the outer gutter. */
  edge?: boolean;
  /** Placement only; the chip's own face is fixed. */
  className?: string;
  /** Visible value at rest; omit for an icon-only copy action. */
  children?: ReactNode;
}) {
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
  const tapPress = useTapPress(copy, isCopying);
  const statusLabel = isCopying
    ? 'Copying…'
    : isCopied
      ? 'Copied'
      : error
        ? 'Copy failed. Try again.'
        : label;
  const statusTitle = error || (isCopying || isCopied ? statusLabel : (title ?? label));
  const failure =
    error && !onError ? (
      <span role="alert" className="sr-only">
        {error} Try again.
      </span>
    ) : null;
  if (children === undefined) {
    const icon = isCopying ? (
      <Spinner />
    ) : isCopied ? (
      <CheckIcon className="size-3 text-ok" />
    ) : error ? (
      <AlertIcon className="size-3 text-err-ink" />
    ) : type === 'image/png' ? (
      <ImageIcon className="size-3" />
    ) : (
      <CopyIcon className="size-3" />
    );
    if (edge) {
      // Reserve less space before the glyph; keep the 44px touch target in the outer gutter.
      return (
        <button
          type="button"
          aria-label={statusLabel}
          title={statusTitle}
          aria-busy={isCopying || undefined}
          disabled={isCopying}
          {...tapPress}
          className={`${iconControlClass} grid h-auto w-8 shrink-0 self-stretch items-center justify-items-end bg-transparent text-dialog-hint transition-colors duration-150 enabled:hover:text-white pl-0 pr-3 -mr-3 after:absolute after:top-0 after:bottom-0 after:left-0 after:-right-3 after:content-[""] motion-reduce:transition-none sm:w-9 sm:pl-0 sm:pr-4 sm:-mr-4 sm:after:-right-2 mouse:h-auto mouse:w-7 mouse:after:content-none ${className}`}
        >
          {icon}
          {failure}
        </button>
      );
    }
    return (
      <IconButton
        label={statusLabel}
        title={statusTitle}
        aria-busy={isCopying || undefined}
        disabled={isCopying}
        variant="quiet"
        density={density}
        onClick={copy}
        className={className}
      >
        {icon}
        {failure}
      </IconButton>
    );
  }
  // ONE control, two rhythms. On a card's band it keeps its own paper, because that band
  // is content and the chip is the only control on it. A SCREEN's band is CHROME: the
  // chip drops its paper for the page's ink and joins the row of quiet controls every
  // other header in the app already wears.
  //
  // The word stays; only the mark answers the press, so the chip never says "Copied"
  // twice. The minimum width keeps the box steady while the word is THERE. Where a
  // phone header has room for the mark alone, the box goes square instead of holding a
  // word's worth of air open beside the control next to it.
  const face =
    density === 'compact'
      ? `min-w-11 border-transparent bg-transparent mouse:min-w-7 sm:min-w-[6ch] ${
          isCopied ? 'text-ok' : 'text-white enabled:hover:text-accent-ink'
        }`
      : `min-w-[6ch] bg-button text-button-foreground ${
          isCopied ? 'border-ok' : error ? 'border-err' : 'border-field-edge'
        }`;
  // On the filled face, ok and err ink fall under 3:1 in light themes (1.4:1 in
  // tokyonight-day), so the state shows in the edge and the word, not in the ink.
  const markInk = density === 'compact' ? { ok: 'text-ok', err: 'text-err-ink' } : { ok: '', err: '' };
  return (
    <button
      type="button"
      onClick={copy}
      aria-label={statusLabel}
      title={statusTitle}
      aria-busy={isCopying || undefined}
      disabled={isCopying}
      className={`relative inline-flex h-8 items-center justify-center gap-1 rounded-none border px-2 text-center font-mono text-ui transition-colors duration-150 after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none mouse:h-7 mouse:text-meta mouse:after:content-none ${face} ${className}`}
    >
      {isCopying ? (
        <Spinner />
      ) : isCopied ? (
        <CheckIcon className={`size-3 ${markInk.ok}`} />
      ) : error ? (
        <AlertIcon className={`size-3 ${markInk.err}`} />
      ) : (
        <CopyIcon className="size-3 opacity-60" />
      )}
      <span className={`min-w-0 truncate ${density === 'compact' ? 'hidden sm:inline' : ''}`}>
        {children}
      </span>
      {failure}
    </button>
  );
}
