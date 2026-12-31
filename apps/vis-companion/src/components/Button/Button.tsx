/**
 * The registry gives screens shared controls. A screen can set a local look with
 * the plain variant and className.
 *
 * How a control is made in the files in this folder, in order:
 *
 * 1. WAIT FOR THE SECOND CALL SITE. One screen's button is that screen's button.
 *    At the second one it moves in here, in the same commit, with both call sites
 *    switched over — a control invented for a single caller is a guess about the
 *    next one, and the guess is what goes stale.
 * 2. VARIANTS AND STATE. Use `variant` and `size` to select the look from
 *    `cva`. Use state props such as `pressed`, `checked`, `open`, and `selected`.
 *    Merge `className` with `cn`. Use it for styles that belong to the call site.
 * 3. TOKENS ONLY. Tailwind v4 utilities over the tokens in `index.css`: no
 *    component CSS, no inline styles, no hex. Keep corners square. Icon buttons
 *    have no fill or padding. Use the row gap and the shared invisible hit area.
 * 4. TWO FACES, AND ONLY TWO. `sm:` answers "is there room" and owns layout
 *    (in a live view, `narrow-pane:` asks the pane instead of the screen);
 *    only `mouse:` may make a control tighter (44px under a finger, 28px under a
 *    pointer). A control has no other responsive behaviour.
 * 5. IT SAYS ITS OWN NAME. Anything without a visible word takes an `aria-label`. A
 *    state uses `aria-pressed` / `aria-expanded` /
 *    `aria-current` — never a colour alone, which a screen reader cannot see and
 *    a colour-blind reader cannot tell apart.
 */
import { Separator } from '@/components/Separator/Separator';
import { Slot, Slottable } from '@radix-ui/react-slot';
import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type ButtonHTMLAttributes, type LabelHTMLAttributes, type ReactNode, type Ref } from 'react';

import { holdPageSelection, useTapPress } from '@/lib/use-tap-press';
import { cn } from '@/lib/utils';
import { Spinner } from '@/components/Spinner/Spinner';
import { useCopy, copyStatus, type ClipboardSource, type ClipboardFormat } from './use-copy';
import { AlertIcon, CheckIcon, CopyIcon, ImageIcon, ChevronIcon, CloseIcon, SidebarIcon } from '@/components/Icons/Icons';
import { buttonControlClass, iconSize } from '@/lib/ui/classes';
import { inlineChip } from '@/lib/ui/inline-chip-variants';
import { buttonVariants, getButtonBehavior } from './button-variants';

// Controls with their own gestures use the native event handlers unchanged.
export const ButtonBase = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
}>(function ButtonBase({ asChild, className, ...props }, ref) {
  const Component = asChild ? Slot : 'button';
  return <Component ref={ref} className={cn(buttonControlClass, className)} {...props} />;
});

// A label can wrap with the prose and lets a drag begin on the text.
// Its button handles keyboard activation and stays in the tab order.
export function InlineButton({
  onPress, className, children, 'aria-label': label, 'aria-expanded': expanded, 'aria-haspopup': popup, ...props
}: LabelHTMLAttributes<HTMLLabelElement> & {
  onPress: () => void;
  ref?: Ref<HTMLLabelElement>;
}) {
  return (
    <label
      {...props}
      data-slot="inline-button"
      onClick={(event) => {
        event.stopPropagation();
        // WebKit forwards a label click even after a drag selected its text.
        const selection = window.getSelection();
        if (event.detail && selection?.rangeCount && !selection.isCollapsed && selection.getRangeAt(0).intersectsNode(event.currentTarget)) {
          event.preventDefault();
        }
      }}
      data-expanded={expanded}
      className={cn(buttonControlClass, 'select-text has-[:focus-visible]:outline-(length:--focus-width) has-[:focus-visible]:outline-accent-edge', className)}
    >
      {children}
      <button
        type="button"
        className="sr-only"
        aria-label={label}
        aria-expanded={expanded}
        aria-haspopup={popup}
        onClick={(event) => {
          event.stopPropagation();
          onPress();
        }}
      />
    </label>
  );
}

type ButtonStyle = VariantProps<typeof buttonVariants>;
export type ButtonAction = Pick<ButtonHTMLAttributes<HTMLButtonElement>, 'title' | 'onMouseDown' | 'disabled'> & {
  'aria-label': string;
  onClick: NonNullable<ButtonHTMLAttributes<HTMLButtonElement>['onClick']>;
  nativeClick?: boolean;
};

type ButtonProps = ButtonHTMLAttributes<HTMLButtonElement> & ButtonStyle & {
  asChild?: boolean;
  /** Decorative icons share the label's action and focus target. */
  leadingIcon?: ReactNode;
  trailingIcon?: ReactNode;
  /** Give the trailing icon its own focus and click target. Defaults to a cross. */
  trailingAction?: ButtonAction;
  /** Wait for the browser's click event, for example when a gesture owns pointer release. */
  nativeClick?: boolean;
};

// A ref lets the owner measure an anchor or return focus to the same control.
export const Button = forwardRef<HTMLButtonElement, ButtonProps | CopyProps>(function Button(props, ref) {
  return 'copy' in props ? <ClipboardAction {...props} ref={ref} /> : <ButtonFace {...props} ref={ref} />;
});

const ButtonFace = forwardRef<HTMLButtonElement, ButtonProps>(function ButtonFace(
  {
    variant = 'default',
    size: requestedSize,
    align,
    asChild = false,
    nativeClick = false,
    leadingIcon,
    trailingIcon,
    trailingAction,
    className,
    type,
    disabled = false,
    onClick,
    onPointerDown,
    onPointerUp,
    children,
    ...props
  },
  ref,
) {
  const size = requestedSize ?? (variant === 'close' ? 'icon' : 'default');
  const face = disabled && variant === 'band-primary' ? 'band' : variant;
  const behavior = getButtonBehavior(face, size);
  const tapPress = useTapPress(
    onClick,
    disabled,
    behavior === 'composer'
      ? (event) => {
        holdPageSelection(event);
        onPointerDown?.(event);
      }
      : onPointerDown,
    onPointerUp,
  );
  const handlers = asChild || nativeClick || behavior === 'native' ? { onClick, onPointerDown, onPointerUp } : tapPress;
  const endIcon = trailingAction ? null : trailingIcon;
  const hasIcons = leadingIcon != null || endIcon != null;
  const content = hasIcons ? [
    leadingIcon && <span key="leading" aria-hidden="true" className="inline-flex shrink-0">{leadingIcon}</span>,
    <Slottable key="label">{children}</Slottable>,
    endIcon && <span key="trailing" aria-hidden="true" className="inline-flex shrink-0">{endIcon}</span>,
  ] : children;
  const defaultType = asChild || behavior === 'form' ? undefined : 'button';

  const tab = props.role === 'tab';
  const selected = props['aria-selected'] === true;
  const inline = face === 'info' && size === 'inline';
  const style = buttonVariants({ variant: face, size, align });
  const primary = (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      data-slot="button"
      data-action={face === 'close' || face === 'sidebar' ? face : undefined}
      title={face === 'close' ? props['aria-label'] : undefined}
      data-shaped={!trailingAction && (behavior === 'form' || (face === 'info' && !inline)) || undefined}
      type={type ?? defaultType}
      disabled={disabled}
      className={cn(
        inline ? inlineChip() : style,
        hasIcons && 'inline-flex items-center justify-center gap-(--layout-xs)',
        trailingAction && !tab && !inline && '-my-(--layout-pixel) h-auto min-h-0 self-stretch pr-0 sm:pr-0 mouse:min-h-0',
        trailingAction && !tab && 'min-w-0 flex-1 border-0 bg-transparent focus-visible:ring-inset',
        inline && trailingAction && 'pr-(--layout-xs)',
        inline && 'hover:underline active:opacity-(--hover-opacity)',
        className,
      )}
      {...handlers}
      {...props}
    >
      {asChild ? content : renderButtonContent(face, size, behavior === 'composer', content)}
    </ButtonBase>
  );
  if (!trailingAction) return primary;

  // Separate native buttons keep keyboard activation and pointer events independent.
  return (
    <span data-button-group data-shaped={(!tab && !inline) || undefined} className={cn(
      tab ? 'flex max-w-48 shrink-0' : inline ? inlineChip({ editing: true, split: true })
        : [style, 'inline-flex items-stretch p-0 sm:px-0 after:content-none'],
      tab && selected && 'bg-accent',
    )}>
      {primary}
      <Button
        variant="plain"
        title={trailingAction['aria-label']}
        {...trailingAction}
        disabled={disabled || trailingAction.disabled}
        className={cn(
          'relative inline-flex shrink-0 items-center justify-center enabled:hover:opacity-(--hover-opacity) enabled:active:opacity-(--hover-opacity) app-focus-ring',
          tab && 'pr-(--layout-compact) pointer-coarse:after:absolute pointer-coarse:after:inset-y-0 pointer-coarse:after:right-0 pointer-coarse:after:w-9',
          tab && (selected ? 'text-accent-foreground' : 'text-dialog-hint'),
          !tab && (inline ? 'h-4 w-6 mouse:w-(--layout-lg)' : '-my-(--layout-pixel) pl-(--layout-xs) pr-(--layout-button-inset) sm:pr-(--layout-button-wide-inset) after:absolute after:inset-x-0 after:-inset-y-[6px] mouse:after:content-none'),
        )}
      >
        {trailingIcon ? <span className="inline-flex" aria-hidden="true">{trailingIcon}</span>
          : <CloseIcon className={inline ? iconSize.chip : tab ? iconSize.action : iconSize.mark} />}
      </Button>
    </span>
  );
});
Button.displayName = 'Button';

function renderButtonContent(
  variant: ButtonStyle['variant'],
  size: ButtonStyle['size'],
  isComposer: boolean,
  children: ReactNode,
) {
  if (variant === 'close') return size === 'band-leading'
    ? <ChevronIcon back className={iconSize.action} />
    : <CloseIcon className={iconSize.action} />;
  if (variant === 'sidebar' && children == null) return <SidebarIcon className={iconSize.action} aria-hidden />;
  if (isComposer) return <span className="relative grid place-items-center [&>svg]:size-(--icon-action)">{children}</span>;
  if (variant === 'band' || variant === 'band-primary') {
    return (
      <span className={cn(
        size === 'icon'
          ? 'pointer-events-none grid size-(--height-lg) place-items-center'
          : 'translate-y-px',
        variant === 'band-primary' && 'text-accent-foreground',
      )}>
        {children}
      </span>
    );
  }
  return children;
}

type LoadMoreProps = ButtonHTMLAttributes<HTMLButtonElement> & {
  'aria-label': string;
  variant?: 'default' | 'destructive';
};

/** A rule marks where the content stops. Without a load action it reports only the count. */
export const LoadMore = forwardRef<HTMLButtonElement | HTMLDivElement, LoadMoreProps>(function LoadMore(
  { 'aria-label': label, variant = 'default', className, children, onClick, ...props },
  ref,
) {
  // Use the error ink and rule on the error surface to keep the count legible.
  const face = variant === 'destructive' ? 'load-more-error' : 'load-more';
  const line = cn('min-w-3 flex-1', variant === 'destructive' && 'border-err-edge');
  const content = (
    <>
      <Separator orientation="horizontal" decorative className={line} />
      <span className="min-w-0 truncate">{children}</span>
      <Separator orientation="horizontal" decorative className={line} />
    </>
  );

  if (!onClick) {
    return (
      <div
        ref={ref as Ref<HTMLDivElement>}
        data-slot="load-more"
        aria-label={label}
        className={cn(buttonVariants({ variant: face, size: 'passive' }), className)}
      >
        {content}
      </div>
    );
  }

  return (
    <Button
      ref={ref as Ref<HTMLButtonElement>}
      data-slot="load-more"
      variant={face}
      className={className}
      aria-label={label}
      onClick={onClick}
      {...props}
    >
      {content}
    </Button>
  );
});
LoadMore.displayName = 'LoadMore';

type CopyProps = Omit<ButtonProps, 'type' | 'value' | 'onError'> & {
  copy: ClipboardSource;
  format?: ClipboardFormat;
  label: string;
  /** Keep this glyph in place and show status in ink. */
  fixedIcon?: ReactNode;
  onError?: (message: string) => void;
};

const FIXED_ICON_INK = { idle: '', copying: '', copied: 'text-ok', error: 'text-err-ink' };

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
function ClipboardAction({
  ref,
  asChild = false,
  fixedIcon,
  leadingIcon,
  trailingIcon,
  copy: value,
  format: type = 'text/plain',
  label,
  title,
  onError,
  size = 'default',
  variant,
  className,
  children,
  disabled,
  onClick,
  ...props
}: CopyProps & { ref?: Ref<HTMLButtonElement> }) {
  const { copy, isCopied, isCopying, error } = useCopy({ value, type, label, onClick, onError, disabled });
  const isDisabled = disabled || isCopying;
  const { status, statusLabel, statusTitle } = copyStatus({ isCopying, isCopied, error, label, title });
  const failure = <CopyFailure message={onError ? '' : error} />;
  const iconOnly = children === undefined;
  const compact = size === 'sm';
  const { icon } = copyGlyph({ iconOnly, compact, type, status });
  const showResult = !iconOnly && !compact && !onError && !asChild;
  const content = !iconOnly && (asChild
    ? <Slottable child={children}>{(child) => <CopyValue compact={compact}>{child}</CopyValue>}</Slottable>
    : <CopyValue compact={compact}>{children}</CopyValue>);
  const idleIcon = status === 'idle' ? leadingIcon ?? icon : icon;
  const control = (
    <ButtonFace
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      variant={variant ?? (iconOnly || compact ? 'ghost' : 'outline')}
      size={iconOnly ? (compact ? 'icon' : size === 'default' ? 'icon-roomy' : size) : compact ? 'default' : size}
      nativeClick={!iconOnly}
      leadingIcon={iconOnly || asChild || leadingIcon === null ? undefined : idleIcon}
      trailingIcon={trailingIcon}
      aria-label={statusLabel}
      data-action="copy"
      aria-busy={isCopying || undefined}
      disabled={isDisabled}
      title={statusTitle}
      onClick={copy}
      className={cn(iconOnly ? fixedIcon && FIXED_ICON_INK[status] : [
        'max-w-full',
        compact && 'min-w-(--layout-control-width) px-(--layout-sm) sm:min-w-[6ch]',
        !compact && isCopied && 'border-ok',
        !compact && error && 'border-err',
      ], className)}
      {...props}
    >
      {iconOnly ? fixedIcon ?? icon : asChild && icon}
      {iconOnly && fixedIcon && <span className="sr-only" role="status">{isCopied ? statusLabel : ''}</span>}
      {showResult ? <span className="relative grid min-w-0">
        <span className={cn('truncate', isCopied && 'invisible')}>{children}</span>
        {isCopied && <span role="status" className="absolute inset-0 truncate">Copied</span>}
      </span> : content}
      {!showResult && failure}
    </ButtonFace>
  );
  if (!showResult || !error) return control;
  return <>{control}<span role="alert">Could not copy. Try again.</span></>;
}

function copyGlyph({ iconOnly, compact, type, status }: {
  iconOnly: boolean;
  compact: boolean;
  type: ClipboardFormat;
  status: keyof typeof FIXED_ICON_INK;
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
