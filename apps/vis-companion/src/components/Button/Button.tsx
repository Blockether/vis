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
import { Slot, Slottable } from '@radix-ui/react-slot';
import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type ButtonHTMLAttributes, type LabelHTMLAttributes, type ReactNode, type Ref } from 'react';

import { holdPageSelection, useTapPress } from '@/lib/use-tap-press';
import { cn } from '@/lib/utils';
import { ChevronIcon, CloseIcon, SidebarIcon } from '@/components/Icons/Icons';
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
export const Button = forwardRef<HTMLButtonElement, ButtonProps>(function ButtonControl(
  {
    variant = 'default',
    size = 'default',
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

type CloseButtonProps = ButtonHTMLAttributes<HTMLButtonElement> & {
  'aria-label': string;
  size?: 'icon' | 'sm' | 'band' | 'band-leading';
};

/** The close mark uses a chevron when the leading cell goes back to a parent screen. */
export const CloseButton = forwardRef<HTMLButtonElement, CloseButtonProps>(function CloseButton(
  { 'aria-label': label, size = 'icon', ...props },
  ref,
) {
  return (
    <Button ref={ref} data-slot="close-button" variant="close" size={size} aria-label={label} title={label} {...props}>
      {size === 'band-leading' ? (
        <ChevronIcon back className={iconSize.action} />
      ) : (
        <CloseIcon className={iconSize.action} />
      )}
    </Button>
  );
});
CloseButton.displayName = 'CloseButton';

type SidebarToggleProps = ButtonHTMLAttributes<HTMLButtonElement> & {
  open: boolean;
  onOpenChange?: (open: boolean) => void;
};

/** Keep the toggle at the pane edge so it stays in place when the session list closes. */
export const SidebarToggle = forwardRef<HTMLButtonElement, SidebarToggleProps>(function SidebarToggle(
  { open, onOpenChange, onClick, ...props },
  ref,
) {
  const label = open ? 'Hide the session list' : 'Show the session list';
  return (
    <Button
      ref={ref}
      data-slot="sidebar-toggle"
      variant="sidebar"
      aria-label={label}
      title={label}
      aria-expanded={open}
      onClick={(event) => {
        onClick?.(event);
        if (!event.defaultPrevented) onOpenChange?.(!open);
      }}
      {...props}
    >
      <SidebarIcon className={iconSize.action} aria-hidden />
    </Button>
  );
});
SidebarToggle.displayName = 'SidebarToggle';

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
  const line = cn('h-px min-w-3 flex-1', variant === 'destructive' ? 'bg-err-edge' : 'bg-edge-strong');
  const content = (
    <>
      <span aria-hidden="true" className={line} />
      <span className="min-w-0 truncate">{children}</span>
      <span aria-hidden="true" className={line} />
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
