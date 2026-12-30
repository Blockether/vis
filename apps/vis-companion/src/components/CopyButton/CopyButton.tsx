import { Slottable } from '@radix-ui/react-slot';
import {
  forwardRef,
  useEffect,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type ComponentProps,
  type MouseEvent,
  type ReactNode,
} from 'react';
import { cn } from '@/lib/utils';
import { AlertIcon, CheckIcon, CopyIcon, ImageIcon } from '@/components/Icons/Icons';
import { copyEdgeClass } from './copy-button-variants';
import { Button } from '@/components/Button/Button';
import { Spinner } from '@/components/Spinner/Spinner';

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

type CopyProps = Omit<ButtonHTMLAttributes<HTMLButtonElement>, 'type' | 'value' | 'onError'> & {
  asChild?: boolean;
  /** Text or a lazy source that stops when the control unmounts. */
  value: string | ((signal: AbortSignal) => Promise<string | Blob>);
  /** The clipboard format. */
  type?: 'text/plain' | 'image/png';
  label: string;
  /** Keep the glyph in place and show copy status in ink. */
  fixedIcon?: ReactNode;
  /** Pass null to hide the copy glyph on a labelled button. */
  leadingIcon?: ReactNode;
  trailingIcon?: ReactNode;
  /** An empty message clears the previous failure. */
  onError?: (message: string) => void;
  /** Small joins the screen header. Both sizes keep the same touch height. */
  size?: 'default' | 'sm';
  /** Edge keeps its icon on the execution band's trailing inset. */
  variant?: 'default' | 'edge';
  children?: ReactNode;
};

const FIXED_ICON_INK = { idle: '', copying: '', copied: 'text-ok', error: 'text-err-ink' };

/** The icon alone. A fixed icon keeps its glyph, shows the status in ink and reads a finished copy aloud. */
function CopyGlyphButton({ icon, fixedIcon, status, className, children, ...props }: ComponentProps<typeof Button> & {
  icon: ReactNode;
  fixedIcon: ReactNode;
  status: keyof typeof FIXED_ICON_INK;
}) {
  return (
    <Button {...props} variant="ghost" className={cn(className, fixedIcon && FIXED_ICON_INK[status])}>
      {fixedIcon ?? icon}
      {fixedIcon && <span className="sr-only" role="status">{status === 'copied' ? props['aria-label'] : ''}</span>}
      {children}
    </Button>
  );
}

function CopyFailure({ message }: { message: string }) {
  if (!message) return null;
  return <span role="alert" className="sr-only">{message} Try again.</span>;
}

function CopyValue({ compact, children }: { compact: boolean; children: ReactNode }) {
  return <span className={cn('min-w-0 truncate', compact && 'hidden sm:inline')}>{children}</span>;
}

/**
 * Copy without activating the surrounding header. An icon shows the result.
 * Pass children to keep a value, such as a session ID, visible.
 */
export const CopyButton = forwardRef<HTMLButtonElement, CopyProps>(function CopyButton({
  asChild = false,
  fixedIcon,
  leadingIcon,
  trailingIcon,
  value,
  type = 'text/plain',
  label,
  title,
  onError,
  size = 'default',
  variant = 'default',
  className,
  children,
  disabled,
  onClick,
  onPointerDown,
  onPointerUp,
  ...props
}, ref) {
  const { copy, isCopied, isCopying, error } = useCopy({ value, type, label, onClick, onError, disabled });
  const isDisabled = disabled || isCopying;
  const { status, statusLabel, statusTitle } = copyStatus({ isCopying, isCopied, error, label, title });
  const failure = <CopyFailure message={onError ? '' : error} />;
  const iconOnly = children === undefined;
  const compact = size === 'sm';
  const { icon } = copyGlyph({ iconOnly, compact, type, status });
  const stateProps = {
    'data-slot': 'copy-button',
    'aria-busy': isCopying || undefined,
    disabled: isDisabled,
    title: statusTitle,
  };

  if (iconOnly && variant === 'default') {
    return (
      <CopyGlyphButton
        ref={ref}
        aria-label={statusLabel}
        {...stateProps}
        size={compact ? 'icon' : 'icon-roomy'}
        onClick={copy}
        onPointerDown={onPointerDown}
        onPointerUp={onPointerUp}
        className={className}
        {...props}
        icon={icon}
        fixedIcon={fixedIcon}
        status={status}
      >
        {failure}
      </CopyGlyphButton>
    );
  }

  const showResult = !iconOnly && !compact && !onError && !asChild;
  const content = !iconOnly && (asChild
    ? <Slottable child={children}>{(child) => <CopyValue compact={compact}>{child}</CopyValue>}</Slottable>
    : <CopyValue compact={compact}>{children}</CopyValue>);
  const idleIcon = status === 'idle' ? leadingIcon ?? icon : icon;
  const control = (
    <Button
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      variant={iconOnly ? 'plain' : compact ? 'ghost' : 'outline'}
      nativeClick={!iconOnly}
      leadingIcon={iconOnly || asChild || leadingIcon === null ? undefined : idleIcon}
      trailingIcon={trailingIcon}
      aria-label={statusLabel}
      {...stateProps}
      onClick={copy}
      onPointerDown={onPointerDown}
      onPointerUp={onPointerUp}
      className={cn(iconOnly ? copyEdgeClass : [
        'max-w-full',
        compact && 'min-w-(--layout-control-width) px-(--layout-sm) sm:min-w-[6ch]',
        !compact && isCopied && 'border-ok',
        !compact && error && 'border-err',
      ], className)}
      {...props}
    >
      {(iconOnly || asChild) && icon}
      {showResult ? <span className="relative grid min-w-0">
        <span className={cn('truncate', isCopied && 'invisible')}>{children}</span>
        {isCopied && <span role="status" className="absolute inset-0 truncate">Copied</span>}
      </span> : content}
      {!showResult && failure}
    </Button>
  );
  if (!showResult || !error) return control;
  return <>{control}<span role="alert">Could not copy. Try again.</span></>;
});
CopyButton.displayName = 'CopyButton';

function useCopy({ value, type = 'text/plain', label, onClick, onError, disabled }: CopyProps) {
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

function copyStatus({ isCopying, isCopied, error, label, title }: {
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

function copyGlyph({ iconOnly, compact, type, status }: {
  iconOnly: boolean;
  compact: boolean;
  type: "image/png" | "text/plain";
  status: "idle" | "error" | "copying" | "copied";
}) {
  // The filled face uses the border for status. Status ink on the fill has low contrast.
  const icon = {
    copying: <Spinner className={iconOnly ? undefined : 'size-(--icon-mark) [&_svg]:size-(--icon-mark)'} />,
    copied: <CheckIcon className={cn('size-(--icon-mark)', (iconOnly || compact) && 'text-ok')} />,
    error: <AlertIcon className={cn('size-(--icon-mark)', (iconOnly || compact) && 'text-err-ink')} />,
    idle: iconOnly && type === 'image/png'
      ? <ImageIcon className="size-(--icon-mark)" />
      : <CopyIcon className={cn('size-(--icon-mark)', !iconOnly && 'opacity-(--muted-opacity)')} />,
  }[status];
  return { icon };
}
