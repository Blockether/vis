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
import { Slot } from '@radix-ui/react-slot';
import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type ButtonHTMLAttributes, type HTMLAttributes, type ReactNode, type Ref, type SyntheticEvent } from 'react';

import { holdPageSelection, useTapPress } from '@/lib/use-tap-press';
import { cn } from '@/lib/utils';
import { ChevronIcon, CloseIcon, SidebarIcon } from '../icons';
import { buttonControlClass } from './classes';
import { buttonVariants, getButtonBehavior } from './button-variants';

// Controls with their own gestures use the native event handlers unchanged.
export const ButtonBase = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
}>(function ButtonBase({ asChild, className, ...props }, ref) {
  const Component = asChild ? Slot : 'button';
  return <Component ref={ref} className={cn(buttonControlClass, className)} {...props} />;
});

/** Restores the tab stop that a mouse press dropped. */
function dropTabStopUntilRelease(control: HTMLElement) {
  control.removeAttribute('tabindex');
  const restore = () => {
    control.tabIndex = 0;
    window.removeEventListener('pointerup', restore, true);
    window.removeEventListener('pointercancel', restore, true);
  };
  window.addEventListener('pointerup', restore, true);
  window.addEventListener('pointercancel', restore, true);
}

// A native button is an atomic box. File paths and chips in prose must wrap with the line.
// Chromium starts no text selection on a focusable element, so a mouse press drops the
// tab stop until release: a drag that starts here selects, like the words around it.
export function InlineButton({ onPress, className, onPointerDown, ...props }: HTMLAttributes<HTMLSpanElement> & {
  onPress: () => void;
  ref?: Ref<HTMLSpanElement>;
}) {
  const press = (event: SyntheticEvent) => {
    event.preventDefault();
    event.stopPropagation();
    onPress();
  };
  return (
    <span
      {...props}
      role="button"
      tabIndex={0}
      className={cn(buttonControlClass, 'select-text', className)}
      onPointerDown={(event) => {
        onPointerDown?.(event);
        if (event.pointerType === 'mouse' && event.button === 0) dropTabStopUntilRelease(event.currentTarget);
      }}
      onClick={press}
      onKeyDown={(event) => {
        if (event.key === 'Enter' || event.key === ' ') press(event);
      }}
    />
  );
}

type ButtonStyle = VariantProps<typeof buttonVariants>;
type ButtonProps = ButtonHTMLAttributes<HTMLButtonElement> & ButtonStyle & {
  asChild?: boolean;
  /** Wait for the browser's click event, for example when a gesture owns pointer release. */
  nativeClick?: boolean;
  /** Show the progress of a press-and-hold in the composer. */
  holding?: boolean;
};

// A ref lets the owner measure an anchor or return focus to the same control.
export const Button = forwardRef<HTMLButtonElement, ButtonProps>(function Button(
  {
    variant = 'default',
    size = 'default',
    align,
    pressEffect,
    asChild = false,
    nativeClick = false,
    holding = false,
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
  const defaultType = asChild || behavior === 'form' ? undefined : 'button';

  return (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      data-slot="button"
      type={type ?? defaultType}
      disabled={disabled}
      className={cn(buttonVariants({ variant: face, size, align, pressEffect }), className)}
      {...handlers}
      {...props}
    >
      {asChild ? children : renderButtonContent(face, size, behavior === 'composer', holding, children)}
    </ButtonBase>
  );
});
Button.displayName = 'Button';

function renderButtonContent(
  variant: ButtonStyle['variant'],
  size: ButtonStyle['size'],
  isComposer: boolean,
  holding: boolean,
  children: ReactNode,
) {
  if (isComposer) {
    return (
      <>
        {holding && (
          <span aria-hidden="true" className="pointer-events-none absolute inset-0 overflow-hidden">
            <span className="absolute inset-0 origin-bottom scale-y-100 bg-accent/30 transition-transform duration-[450ms] ease-linear starting:scale-y-0 motion-reduce:hidden" />
          </span>
        )}
        <span className="relative grid place-items-center">{children}</span>
      </>
    );
  }
  if (variant === 'band' || variant === 'band-primary') {
    return (
      <span className={cn(
        size === 'icon'
          ? 'pointer-events-none grid size-8 place-items-center transition-transform duration-150 group-active:scale-[0.94] group-disabled:scale-100 motion-reduce:transition-none mouse:size-7'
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
        <ChevronIcon back className="mx-(--layout-pixel) size-3.5" />
      ) : (
        <CloseIcon className={size === 'sm' ? 'size-2.5' : undefined} />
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
      <SidebarIcon className="size-4" aria-hidden />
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
