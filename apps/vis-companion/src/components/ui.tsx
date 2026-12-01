/**
 * THE CONTROL VOCABULARY. Every pressable thing in the app is one of these, and a
 * screen COMPOSES them — a screen never paints a control of its own.
 *
 * How a control is made here, in order:
 *
 * 1. WAIT FOR THE SECOND CALL SITE. One screen's button is that screen's button.
 *    At the second one it moves in here, in the same commit, with both call sites
 *    switched over — a control invented for a single caller is a guess about the
 *    next one, and the guess is what goes stale.
 * 2. THE PROPS NAME A STATE, NEVER A PAINT: `isOn`, `isSelected`, `isBusy`,
 *    `tone`, `density`, `variant`. A caller may not hand paint down — the only
 *    `className` a control accepts POSITIONS it (`flex-1`, `shrink-0`, a grid
 *    cell).
 * 3. TOKENS ONLY. Tailwind v4 utilities over the tokens in `index.css`: no
 *    component CSS, no inline styles, no hex. Surfaces and controls use square
 *    corners (`rounded-none`), including switches, chips, fields and sheets.
 * 4. TWO FACES, AND ONLY TWO. `sm:` answers "is there room" and owns layout
 *    (in a live view, `narrow-pane:` asks the pane instead of the screen);
 *    only `mouse:` may make a control tighter (44px under a finger, 28px under a
 *    pointer). A control has no other responsive behaviour.
 * 5. IT SAYS ITS OWN NAME. Anything without a visible word takes a `label` and
 *    wears it as `aria-label`, and a state is `aria-pressed` / `aria-expanded` /
 *    `aria-current` — never a colour alone, which a screen reader cannot see and
 *    a colour-blind reader cannot tell apart.
 * 6. A STORY SHOWS A STATE THAT CAN BREAK. Draw a new control once in
 *    `ui.stories.tsx`. A component that needs data gets one story file beside
 *    it, with its data in `dev/story-data.ts`. Add a story only for a new state,
 *    such as a long name, zero, busy or failed. Do not add a story for a
 *    viewport, a theme or a pointer: the toolbar switches those. The suite tests
 *    behaviour; the gallery is where people LOOK at the design.
 */
import {
  createContext,
  forwardRef,
  useContext,
  useCallback,
  useEffect,
  useId,
  useImperativeHandle,
  useLayoutEffect,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type CSSProperties,
  type HTMLAttributes,
  type InputHTMLAttributes,
  type KeyboardEvent,
  type MouseEvent,
  type PointerEvent,
  type ReactNode,
  type RefObject,
  type TextareaHTMLAttributes,
} from 'react';

import { createPortal } from 'react-dom';
import viewSchema from '../../../../packages/vis-contract/resources/vis-contract/schema/view.json';

import { EDGE_MARGIN, menuPosition, spanningPosition } from '../lib/anchored-menu';
import type { ViewFlexLayout, ViewGridLayout, ViewGap, ViewSize } from '../lib/view';
import { useBackLayer, useEdgeBack } from '../lib/edge-back';
import {
  AlertIcon,
  CheckIcon,
  ChevronIcon,
  CloseIcon,
  CopyIcon,
  ImageIcon,
  KeyArrowIcon,
  SidebarIcon,
} from './icons';
import { shortcutArrow, shortcutGlyph } from '../lib/app-shortcuts';

/**
 * Shared reading roles for settings, lists and forms. Size, weight and quiet ink
 * belong to the role; callers control placement only. ONE STEP FOR BOTH FACES: a
 * heading, a label and an option each took a step UP under a finger, so the sheet
 * that reads as a column on a desktop read as a poster on a phone — a provider's
 * whole name claimed the width of the screen and clipped mid-word. Only a
 * control's BOX is tighter under a pointer; the words are the same size on both,
 * and descriptions and metadata never shrink below their readable steps.
 * Use inherited ink inside a selected control or a semantic status container.
 */
/**
 * Rows one level under a subheading, such as the settings of one extension: labels,
 * options, descriptions and metadata take one step smaller, so the subheading leads.
 */
export const CompactText = createContext(false);

export function Text({
  variant,
  as: Tag = 'span',
  tone = 'default',
  className = '',
  ...props
}: HTMLAttributes<HTMLElement> & {
  variant: 'page' | 'band' | 'group' | 'heading' | 'section' | 'label' | 'option' | 'description' | 'meta';
  as?: 'span' | 'p' | 'h3' | 'h4' | 'h5' | 'h6';
  tone?: 'default' | 'inherit';
}) {
  const isCompact = useContext(CompactText);
  const compact = {
    label: 'text-ui font-medium',
    option: 'text-ui font-normal',
    description: 'text-meta font-normal',
    meta: 'text-meta font-normal',
  } as Record<string, string>;
  const role = (isCompact ? compact[variant] : undefined) ?? {
    // Settings levels shrink from the column to the band to its groups; rows stay `label`.
    // A row is one step under the chat type: a dense settings list reads as a list (user).
    page: 'text-head font-semibold',
    band: 'text-subhead font-semibold',
    group: 'text-ui font-bold uppercase tracking-[0.06em]',
    heading: 'text-title font-semibold',
    section: 'text-body font-semibold',
    label: 'text-body font-medium',
    option: 'text-body font-normal',
    description: 'text-ui font-normal',
    meta: 'text-ui font-normal',
  }[variant];
  const ink =
    tone === 'inherit'
      ? 'text-inherit'
      : variant === 'description' || variant === 'meta' || variant === 'group'
        ? 'text-dialog-hint'
        : 'text-white';
  return (
    <Tag
      {...props}
      className={`font-mono normal-case tracking-normal ${role} ${ink} ${className}`}
    />
  );
}

/** A transparent action over a card. Other actions sit beside it, never inside it. */
export function SurfaceButton({ onClick, className = '', ...props }: ButtonHTMLAttributes<HTMLButtonElement>) {
  return (
    <button type="button" onClick={onClick}
      className={`absolute inset-0 focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-accent ${className}`}
      {...props}
    />
  );
}

// Ref-forwarding: a button that ANCHORS something (a popover, a focus return) has
// to be measurable by its owner, and cloning the element's classes at the call site
// to get a bare <button> is how a design system drifts.
export const Button = forwardRef<
  HTMLButtonElement,
  ButtonHTMLAttributes<HTMLButtonElement> & {
    /**
     * FOUR RANKS AND ONE CONTEXT.
     *
     * The rank is what the reader is being told about the verb, and there are only
     * ever four of those: `primary` is the thing this screen exists for, `secondary`
     * is a real control beside it, `quiet` is chrome that must not draw a frame, and
     * `danger` is destructive. They used to be spelled `solid`/`ghost`, which name
     * the PAINT rather than the rank, so a call site had to know the palette to
     * choose; `inverse` was a fifth paint-name with one call site, and one screen's
     * "Add machine" is not a rank of its own.
     *
     * `overlay` is not a rank at all: it is the same control floating over CONTENT —
     * a thumbnail, a picture — where the app's paper is not underneath, so it has to
     * bring its own. It stays a variant because a face is decided here or it is
     * decided by Tailwind's emission order at a call site, never by a `className`.
     */
    variant?: 'primary' | 'secondary' | 'quiet' | 'danger' | 'overlay' | 'remove';
    /**
     * Press feedback. `scale` is the default nudge; `none` is for a button that
     * ANCHORS something (a popover) or sits in a segmented group — a transform
     * moves the box the menu was measured against and makes the group breathe
     * under the finger.
     */
    pressEffect?: 'scale' | 'none';
    /**
     * Text buttons share a 32px touch face and a 28px pointer face.
     * Invisible reach preserves a 44px touch target; owners leave at least 8px
     * between adjacent targets. `compact` centres the button in a header and
     * uses metadata type under a pointer. `panel` keeps fixed horizontal padding.
     * `inline` sits inside a one-line row or band: a 24px touch / 20px pointer face
     * with invisible reach to 44px, so it never makes the row taller.
     */
    density?: 'default' | 'compact' | 'panel' | 'inline';
  }
>(function Button(
  {
    variant = 'primary',
    pressEffect = 'scale',
    density = 'default',
    className = '',
    disabled = false,
    onClick,
    onPointerDown,
    onPointerUp,
    ...props
  },
  ref,
) {
  const tapPress = useTapPress(onClick, disabled, onPointerDown, onPointerUp);
  // Disabled colours belong to each text-button variant.
  const dimmed = 'disabled:border-edge disabled:bg-panel-2 disabled:text-muted';
  // Desktop hover never changes the page ink or the accent ink: after a click the pointer
  // rests on the control, and a changed ink read as a new state. Secondary lays the 5% ink
  // wash that a row hover lays. Quiet still brightens and remove still turns red: those
  // inks are their message. Press feedback and keyboard focus are independent states.
  const styles = {
    primary: `border-accent bg-accent text-accent-foreground ${dimmed}`,
    secondary: `border-field-edge bg-transparent text-white enabled:hover:bg-white/5 ${dimmed}`,
    // Quiet text actions stay frameless beside the primary.
    quiet:
      'border-transparent bg-transparent text-dialog-hint enabled:hover:text-white disabled:border-transparent disabled:bg-transparent disabled:text-muted',
    // TAKING SOMETHING AWAY, when the mark is not the ✕ — a trash can that empties a
    // project of its transcripts. THE WAY OUT ITSELF IS `CloseButton`, the app's one
    // ✕, and never this: the variant carries only the INK the two share.
    //
    // It used to borrow `quiet`, whose ink is `text-dialog-hint` (#6f6a63): on the app
    // bar that put a pale grey mark beside a query and a `Preferences` both at #262626,
    // and an eye reads a faded mark as "disabled" rather than "press me". It carries the
    // page's own ink at rest and turns red only under the pointer, exactly like
    // `CloseButton` — one destructive language, one red.
    remove:
      'border-transparent bg-transparent text-white enabled:hover:text-err-ink disabled:border-transparent disabled:bg-transparent disabled:text-muted',
    // The red stays INK and the fill stays a wash, exactly as `MenuItem`'s danger
    // row does — one destructive language in both.
    danger: `border-err/40 bg-err/10 text-err enabled:hover:text-err-ink ${dimmed}`,
    // A control that floats over CONTENT — a thumbnail, a picture, a note's own first
    // lines — rather than over chrome. It carries its own ink because whatever is under
    // it is not the app's paper, and it wears the same black block every other floating
    // control wears: `bg-ink/80` was ink by NAME only, and in a light theme that token
    // resolves near-white, so the glyph disappeared into the page it sat on. It is a
    // VARIANT rather than a class at the call site because two competing `bg-*` are
    // settled by Tailwind's emission order, never by which one a call site typed last.
    overlay:
      'border-transparent bg-dialog-title text-dialog-title-foreground disabled:border-transparent disabled:bg-panel-2 disabled:text-muted',
    // A split button's caret half is NOT a second variant: it is `primary` with a
    // hairline in `accent-foreground`.
  }[variant];
  // The transform utilities are OMITTED rather than overridden: `active:scale-100`
  // and `active:scale-[0.98]` have equal specificity, so a call-site override would
  // be decided by Tailwind's emission order, not by the call site.
  const press = pressEffect === 'scale' ? 'active:scale-[0.98] disabled:active:scale-100' : '';
  // The pseudo-element extends the padding box (inside the 1px border) to 44px.
  const touchReach =
    'relative after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] mouse:after:content-none';
  const scale = {
    default: `${touchReach} min-h-8 px-2.5 text-ui sm:px-3 mouse:min-h-7`,
    compact: `${touchReach} h-8 min-h-8 px-2.5 self-center text-ui sm:px-3 mouse:h-7 mouse:min-h-7 mouse:text-meta`,
    panel: `${touchReach} min-h-8 px-3 font-mono text-ui mouse:min-h-7`,
    inline:
      'relative inline-flex h-6 min-h-6 self-center items-center justify-center px-2 text-meta after:absolute after:inset-x-0 after:-top-2.5 after:-bottom-2.5 after:content-[""] mouse:h-5 mouse:min-h-5 mouse:after:content-none'
  }[density];
  const frame = `rounded-none py-0.5 ${scale}`;

  return (
    <button
      ref={ref}
      disabled={disabled}
      className={`border text-meta font-bold transition-[background-color,border-color,color,opacity,transform,translate,scale,rotate] duration-150 ${press} focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:cursor-not-allowed disabled:opacity-100 motion-reduce:transition-none ${frame} ${styles} ${className}`}
      {...tapPress}
      {...props}
    />
  );
});

/**
 * One key of a keyboard shortcut, as a small framed cap. The cap is decorative:
 * the control that it labels carries `aria-keyshortcuts` for a screen reader.
 */
export function KeyCap({
  keyName,
  isLit = false,
  isPointerOnly = false,
  size = 'chip',
  className = '',
}: {
  /** The key, as a `KeyboardEvent.key` name such as `ArrowUp`, `Enter` or `q`. */
  keyName: string;
  /** The key was just pressed: the cap echoes it in the accent. */
  isLit?: boolean;
  /** A touch screen has no keys: the cap shows only under a pointer. */
  isPointerOnly?: boolean;
  /**
   * `chip` is the small cap beside a control. `text` takes the size of the text around it,
   * for a list where the key is the thing to read, such as the C-x band.
   */
  size?: 'chip' | 'text';
  className?: string;
}) {
  const ink = isLit ? 'border-accent text-accent-ink' : 'border-field-edge text-dialog-foreground';
  // One display utility, so Tailwind's emission order never decides between two.
  const display = isPointerOnly ? 'hidden mouse:inline-flex' : 'inline-flex';
  const arrow = shortcutArrow(keyName);
  return (
    <kbd
      aria-hidden="true"
      className={`${display} h-[1.4em] min-w-[1.4em] shrink-0 items-center justify-center border bg-panel px-1 font-mono ${size === 'chip' ? 'text-chip' : ''} font-normal normal-case tracking-normal ${ink} ${className}`}
    >
      {arrow ? <KeyArrowIcon direction={arrow} className="size-3" /> : shortcutGlyph(keyName)}
    </kbd>
  );
}

// Icon controls never draw an enclosing border, ring or circular face. Keyboard
// focus adds an underline instead, and in a header it inverts the cell (`index.css`);
// the hit target remains independent of the glyph.
const iconControlClass =
  'icon-control relative border-0 rounded-none focus-visible:outline-none before:pointer-events-none before:absolute focus-visible:before:inset-x-1 focus-visible:before:bottom-0 focus-visible:before:h-0.5 focus-visible:before:bg-current focus-visible:before:content-[""]';

/**
 * A named, borderless icon action. Variants change intent and ink, not framing.
 * The 32px / 28px layout box keeps a 44px touch target through invisible reach.
 * In a settings header, trailing alignment centers the mark on the row chevrons
 * without taking width away from long names and their values.
 */
export const IconButton = forwardRef<
  HTMLButtonElement,
  ButtonHTMLAttributes<HTMLButtonElement> & {
    /** Icon-only, so the name is not optional. */
    label: string;
    variant?: 'primary' | 'secondary' | 'quiet' | 'danger' | 'overlay' | 'remove';
    /**
     * Passed through: a control over a thumbnail is not on a header's rhythm.
     * `band` is the mark that stands BESIDE a header's facts instead of on its
     * trailing rail — a pager's steps — so under a pointer it takes the band's
     * 24px step and reads as chrome rather than as a box. Touch is unchanged.
     */
    density?: 'default' | 'compact' | 'band';
    /** Center the header glyph over a row chevron while keeping its touch target inside the edge. */
    align?: 'center' | 'trailing';
  }
>(function IconButton(
  {
    label,
    className = '',
    variant = 'secondary',
    density = 'compact',
    align = 'center',
    children,
    disabled = false,
    onClick,
    onPointerDown,
    onPointerUp,
    ...props
  },
  ref,
) {
  const tapPress = useTapPress(onClick, disabled, onPointerDown, onPointerUp);
  // A row action keeps its centered box. In settings bands the add glyph instead
  // shares the CHEVRON rail (10px closer to the edge on touch, 8px with a mouse).
  // Extra invisible reach grows inward, not beyond the phone's edge.
  const box = `size-8 self-center place-items-center after:absolute after:-inset-1.5 after:content-[""] mouse:after:content-none ${
    density === 'band' ? 'mouse:size-6' : 'mouse:size-7'
  }`;
  // The ink of a page-ink or accent glyph stays under the pointer, as on `Button`: a toggle
  // that turns primary on a click must not look off while the pointer rests on it.
  const ink = {
    primary: 'bg-transparent text-accent-ink enabled:hover:bg-white/5',
    secondary: 'bg-transparent text-white enabled:hover:bg-white/5',
    quiet: 'bg-transparent text-dialog-hint enabled:hover:text-white',
    danger: 'bg-transparent text-err-ink',
    remove: 'bg-transparent text-white enabled:hover:text-err-ink',
    overlay: 'bg-dialog-title text-dialog-title-foreground',
  }[variant];
  return (
    <button
      ref={ref}
      type="button"
      aria-label={label}
      disabled={disabled}
      className={`${iconControlClass} grid shrink-0 items-center font-bold transition-colors duration-150 disabled:cursor-not-allowed disabled:text-muted motion-reduce:transition-none ${density === 'default' ? 'text-ui' : 'text-ui mouse:text-meta'} ${box} ${ink} ${align === 'trailing' ? 'translate-x-2.5 mouse:translate-x-2 after:-left-3 after:-right-0.5' : ''} ${className}`}
      {...tapPress}
      {...props}
    >
      {children}
    </button>
  );
});

/** An icon that opens an address in a new tab. It has the box and the ink of an `IconButton`. */
export function IconLink({ label, href, children }: { label: string; href: string; children: ReactNode }) {
  return (
    <a
      href={href}
      target="_blank"
      rel="noopener noreferrer"
      aria-label={label}
      title={label}
      className={`${iconControlClass} grid size-8 shrink-0 place-items-center self-center bg-transparent text-white transition-colors duration-150 after:absolute after:-inset-1.5 after:content-[""] hover:bg-white/5 mouse:size-7 mouse:after:content-none motion-reduce:transition-none`}
    >
      {children}
    </a>
  );
}

/**
 * A CHIP: one small word that is ON or OFF, and there is only one of it.
 *
 * A filter over the artifacts, a toggle's three choices, which transport an MCP
 * server speaks — the same question every time, and every screen used to answer
 * it in its own hand: the artifacts strip drew `min-h-7 … text-meta`, the
 * settings choices `min-h-8 … text-chip`, the transport row a third box with no
 * hover at all. Three sizes of the same control, on two screens a tap apart.
 *
 * Selection is the app's amber, exactly as `MachineTab` spells it, and OFF is
 * the frame every other resting control wears — `border-field-edge`, the same
 * edge as `Button`'s `secondary`, `Switch`, `Checkbox` and the fields. It reads at
 * 3:1 on each ground. `border-edge` and `border-edge-strong` are for structure. An
 * enum toggle's choices and the boolean toggle's switch stand one row apart in
 * the same settings list, so they carry one frame or they read as two ranks of
 * control. A chip that leads nowhere (a filter with nothing behind it) is
 * `disabled` and says so by fading, never by inventing a fourth face.
 */
export const Chip = forwardRef<
  HTMLButtonElement,
  ButtonHTMLAttributes<HTMLButtonElement> & { isOn?: boolean }
>(function Chip({ isOn = false, className = '', ...props }, ref) {
  return (
    <button
      ref={ref}
      type="button"
      aria-pressed={isOn}
      className={`relative inline-flex min-h-8 min-w-11 shrink-0 items-center justify-center gap-1.5 border px-2 font-mono text-ui font-bold transition-colors duration-150 after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:cursor-not-allowed disabled:opacity-40 motion-reduce:transition-none mouse:min-h-7 mouse:min-w-7 mouse:text-meta mouse:after:content-none ${
        isOn
          ? 'border-accent bg-accent text-accent-foreground'
          : 'border-field-edge bg-transparent text-dialog-hint enabled:hover:text-white'
      } ${className}`}
      {...props}
    />
  );
});

/**
 * "THERE IS MORE OF THIS", and there is only one of it.
 *
 * A RULE WITH THE WORDS STANDING IN IT, because what is hidden is a CUT: the
 * line is where the content stops and the words say how much stopped there. It
 * used to be a boxed bar wearing an arrow, while the activity band spelled the
 * same promise three other ways — a chevron, a bare `+2 more lines`, a
 * guillemet — so one fact wore four marks and none of them was the shape of a
 * cut. The TUI draws this rule too (`more-rule` in
 * `apps/vis-tui/src/com/blockether/vis/tui/render.clj`), so both surfaces say it
 * the same way.
 *
 * `label` is what a screen reader hears ("Load 12 more artifacts") while the
 * children are what the eye reads. With no `onClick` nothing CAN be loaded —
 * the rest is already gone — so it is a rule and not a button, and it reports
 * the count instead of offering to show it.
 */
export function LoadMore({
  label,
  tone = 'muted',
  className = '',
  children,
  onClick,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  label: string;
  /**
   * The rule takes the paper it lies on: on a failure's own surface the muted
   * ink measures 3.1:1, so there the line and the words are the error's.
   */
  tone?: 'muted' | 'error';
}) {
  const ink = tone === 'error' ? 'text-err-ink' : 'text-dialog-hint';
  const line = tone === 'error' ? 'bg-err-edge' : 'bg-edge-strong';
  const target = onClick ? 'min-h-11 mouse:min-h-7' : 'min-h-6';
  const shape = `mt-1.5 flex ${target} w-full min-w-0 items-center gap-2 font-mono text-meta ${ink} ${className}`;
  const inside = (
    <>
      <span aria-hidden="true" className={`h-px min-w-3 flex-1 ${line}`} />
      <span className="min-w-0 truncate">{children}</span>
      <span aria-hidden="true" className={`h-px min-w-3 flex-1 ${line}`} />
    </>
  );
  if (!onClick) {
    return (
      <div className={shape} aria-label={label}>
        {inside}
      </div>
    );
  }
  return (
    <button
      type="button"
      aria-label={label}
      onClick={onClick}
      className={`${shape} transition-colors duration-150 enabled:hover:text-white focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none`}
      {...props}
    >
      {inside}
    </button>
  );
}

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
    const { copyImage } = await import('../lib/image-share');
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
  // The minimum width keeps "Copy" and "Copied" the same box, so the chip never jumps
  // under the finger that just pressed it — but only while the word is THERE. Where a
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
        {isCopying ? 'Copying…' : isCopied ? 'Copied' : children}
      </span>
      {failure}
    </button>
  );
}

/**
 * A full-width row that opens or selects a provider, model, gateway, artifact
 * version or preset. Hover changes the inherited foreground, never its surface.
 *
 * Framing and density are the two real differences. A row standing on the page
 * needs no frame; a row inside a card needs one. `compact` is a 36px band under
 * touch and 32px under a pointer; invisible slop restores the touch target to 44px
 * without making the paper taller. Selection stays the amber edge over raised paper
 * in every form.
 *
 * `inset` chooses the gutter a row keeps: the dialog's own rail — the same one its
 * title band, its section bands and its choice cells stand on — or the live view's
 * inset, so a row inside that view lines up with the cells above and below it.
 */
export const ListRow = forwardRef<
  HTMLButtonElement,
  ButtonHTMLAttributes<HTMLButtonElement> & {
    isSelected?: boolean;
    isFramed?: boolean;
    density?: 'regular' | 'compact';
    inset?: 'regular' | 'live-view';
  }
>(function ListRow(
  {
    isSelected = false,
    isFramed = false,
    density = 'regular',
    inset = 'regular',
    className = '',
    ...props
  },
  ref,
) {
  const paper = isFramed
    ? `border ${isSelected ? 'border-accent bg-panel-2' : 'border-edge-strong bg-panel'}`
    : isSelected
      ? 'bg-panel-2'
      : '';
  const spacing =
    density === 'compact'
      ? 'relative min-h-9 py-0.5 after:absolute after:inset-x-0 after:-inset-y-1 after:content-[""] mouse:min-h-8 mouse:py-0 mouse:after:content-none'
      : 'min-h-12 py-2';
  const gutter = inset === 'live-view' ? 'px-(--live-view-inset)' : 'px-3 sm:px-4';
  return (
    <button
      ref={ref}
      type="button"
      // The row's pressable half: `SwipeActions` reads it to carry this row's press
      // and focus paper across its trailing cells.
      data-row-surface=""
      className={`flex w-full min-w-0 items-center gap-2 ${gutter} text-left transition-colors duration-150 enabled:hover:text-accent-ink enabled:active:bg-hover focus-visible:bg-hover focus-visible:outline-none disabled:cursor-default disabled:opacity-50 motion-reduce:transition-none ${paper} ${spacing} ${className}`}
      {...props}
    />
  );
});

/**
 * THE ANSWER TO A DESTRUCTIVE QUESTION, ASKED IN THE ROW ITSELF, and there is
 * only one of it.
 *
 * Deleting one session and forgetting one machine are the same moment: the row
 * is already under the thumb, the question has two answers, and hiding the list
 * behind a scrim to ask it makes a confirmation look like a destination. So the
 * confirm IS the row — the two answers split its own width and stand its full
 * height, and neither of them is a 28px target inside a dialog.
 *
 * The refusal comes FIRST and takes the focus, because the safe answer is the
 * one a mistaken thumb should land on. Enter still answers YES: the person who
 * pressed Delete on a keyboard asked the question and confirms it with Enter.
 * After Tab moves the focus, Enter presses the focused answer again. The
 * committing half wears the red wash
 * `MenuItem`'s danger row and the swipe strip's `Delete` wear, so the ink that
 * means "this does not come back" is the same ink wherever it is asked.
 *
 * THE QUESTION OWNS ITS WHOLE FRAME, AND THE COST STAYS INSIDE. One non-sizing
 * overlay draws an `err-edge` frame. Its top and bottom lie one pixel outside,
 * over the list dividers. Its sides lie inside, because a panel that clips its
 * content would cut off a side outside the block. So a list row, a panel and a
 * bare form all show the same frame, and no caller adds edges of its own. The question does not get taller. A cost
 * sentence stays inside the question rather than reading as the next row's
 * metadata.
 *
 * IT STANDS WHAT THE ROW STOOD. The row hands over its measured `rowHeight`,
 * including its divider. The block takes that as its own minimum, and the
 * answers fill it without an independent floor changing that height. Without
 * a measurement, the answers keep their default floor. A cost sentence can
 * still make the block taller, and its answers keep that floor as well.
 *
 * The question is also the group's own LABEL, for a reader who cannot see the
 * box it is asked in.
 */
export function ConfirmRow({
  question,
  cost,
  keepLabel = 'No, keep',
  confirmLabel,
  isBusy = false,
  rowHeight,
  onKeep,
  onConfirm,
}: {
  /** What is being asked, for a reader who cannot see the row: `Delete alpha?`. */
  question: string;
  /** What committing COSTS, in one sentence, standing inside the same question. */
  cost?: ReactNode;
  /** The refusal, when keeping is not called "No, keep". */
  keepLabel?: string;
  /** The commitment, carrying its own progress while it runs: `Deleting...`. */
  confirmLabel: string;
  isBusy?: boolean;
  /** What the row this replaces STOOD, in px, so the list keeps its own height. */
  rowHeight?: number;
  onKeep: () => void;
  onConfirm: () => void;
}) {
  // Tab means the keyboard chose an answer itself; Enter then presses that one.
  const focusChosenRef = useRef(false);
  const answerOnEnter = (event: KeyboardEvent<HTMLDivElement>) => {
    if (event.key === 'Tab') {
      focusChosenRef.current = true;
      return;
    }
    if (
      event.key !== 'Enter' ||
      event.repeat ||
      event.nativeEvent.isComposing ||
      event.metaKey ||
      event.ctrlKey ||
      event.altKey ||
      event.shiftKey ||
      focusChosenRef.current
    ) {
      return;
    }
    event.preventDefault();
    event.stopPropagation();
    if (!isBusy) onConfirm();
  };
  return (
    // The overlay lies over the neighbours' edges without pixels of its own.
    // `z-[1]` keeps it over the divider that the next row paints.
    <div
      role="group"
      aria-label={question}
      onKeyDown={answerOnEnter}
      className="relative flex flex-col after:pointer-events-none after:absolute after:inset-x-0 after:-inset-y-px after:z-[1] after:border after:border-err-edge"
      style={rowHeight === undefined ? undefined : { minHeight: rowHeight }}
    >
      {cost !== undefined && (
        // The rule that separates the cost from its two answers belongs to the
        // SENTENCE, not to the answers: a border on that row would eat a pixel
        // of the 48px both answers owe a finger.
        <p className="border-b border-err-edge px-3 py-2 font-mono text-chip text-dialog-hint">
          {cost}
        </p>
      )}
      <div
        className={`flex flex-1 items-stretch ${
          rowHeight === undefined || cost !== undefined ? 'min-h-12 mouse:min-h-8' : ''
        }`}
      >
        <button
          type="button"
          autoFocus
          className="flex flex-1 items-center justify-center bg-panel-2 font-mono text-ui font-bold text-dialog-hint transition-colors duration-150 enabled:hover:text-fg enabled:active:bg-hover focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent/60 motion-reduce:transition-none"
          onClick={onKeep}
        >
          {keepLabel}
        </button>
        <button
          type="button"
          disabled={isBusy}
          className="flex flex-1 items-center justify-center border-l border-err-edge bg-err-surface font-mono text-ui font-bold text-err-ink transition-colors duration-150 active:bg-err active:text-white focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-err/70 disabled:opacity-60 motion-reduce:transition-none"
          onClick={onConfirm}
        >
          {confirmLabel}
        </button>
      </div>
    </div>
  );
}

/**
 * Execution names share one semibold weight, whether static or pressable.
 * Font size and primary ink match transcript text; counts stay secondary.
 */
const BAND_NAME = 'font-semibold tracking-[0.06em]';

/** Open an execution in a transient screen; unlike Disclosure, never folds content. */
export function ExecutionAction({
  className = '',
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement>) {
  return (
    <button
      type="button"
      className={`relative flex min-h-9 w-full min-w-0 items-center gap-1.5 text-left font-mono text-ui text-code-result transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none after:absolute after:inset-x-0 after:-inset-y-1 after:-z-10 after:content-[""] mouse:min-h-7 mouse:after:inset-y-0 ${className}`}
      {...props}
    />
  );
}

/**
 * A TRACE ROW YOU EXPAND, and there is only one of it.
 *
 * A tool step's header, the THINKING band and an attachment rail's summary all
 * ask the same question — "show me the rest of this" — and each spelled its own
 * answer: three chevrons (one of them a rotated `›`), three heights, three
 * hovers, and only two of them tagged `data-disclosure-toggle`, which is what
 * the transcript uses to keep the scroll anchored when a row opens.
 *
 * `tone` is the ink of the thing it opens, because that is the only difference —
 * ink INCLUDING the slant: the reasoning a thinking band opens is set in italic,
 * so that band's own name is italic, and bold with it. Its size is the size of
 * `BandLabel`: THINKING, CODE and ACTIVITY head one trace at one text size, as the
 * TUI paints all three through the same bold band label.
 *
 * `chronology` is the odd one because what it opens is not a band at all: it is
 * one step of a run, a sentence in the transcript's own result ink, so the row
 * keeps the weight it is read at and only the chevron says it opens.
 *
 * A `caption` also stops at its own words (`w-auto`): every other tone fills the row
 * it shares, but a caption owns the space above a block, and a press target running
 * the whole width of that block would open the text from empty paper.
 * `caption` is the name of a block that stands OUTSIDE it, over its top-left
 * corner: caps at chip size in hint ink, the caption this app already writes over
 * a field. A framed transport is the loud thing on that row, so its own name steps
 * off the frame instead of competing inside it.
 *
 * Execution and Thinking rows keep the chevron immediately after the NAME, never in a
 * reserved leading column and never at a row edge: what the row adds to that name — a
 * count, a summary, an elapsed time — follows the chevron in `tally`, so the mark that
 * opens the row stands where its words begin. Execution bands are 36px on touch, with
 * invisible reach to 44px, and 28px with a pointer.
 * Compact operation rows use a 24px face with invisible reach to those targets.
 * Place compact rows in an isolated container: the reach stays behind visible
 * controls and content, so adjacent rows never intercept each other's faces.
 * Other bands retain their existing 32px / 24px rhythm.
 */
export function Disclosure({
  isOpen,
  tone = 'muted',
  bleed = false,
  inlineChevron = false,
  alignsWithMarks = false,
  tally,
  density = 'default',
  className = '',
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  isOpen: boolean;
  tone?: 'step' | 'thinking' | 'muted' | 'caption' | 'branch' | 'chronology' | 'execution';
  /**
   * Gives the row's own gutter back: the chevron lines its ink up with the card's
   * leading edge while the press target keeps the padding a finger needs. It is
   * the row's spacing, so it belongs to the row rather than to a `-ml-2 px-2`
   * pair spelled at a call site, where the two halves can drift apart.
   *
   * The paper reaches LEFT and stays flush RIGHT, so the width grows back exactly
   * what the margin took: a fill that began at the chevron's own ink read as a
   * row with nothing in front of it, and one that then stopped eight pixels short
   * of the column it sits in read as a row missing its last eight pixels.
   */
  bleed?: boolean;
  /** Keep the chevron immediately after the label, not at either row edge. */
  inlineChevron?: boolean;
  /**
   * Puts the label on the words column of rows that start with a 12px mark and an 8px
   * gap. The chevron then keeps that 20px step, not its own 18px step, so a live table
   * can show heads and rows in one column.
   */
  alignsWithMarks?: boolean;
  /** Optional metadata after the chevron, so hiding it never shifts the label or icon. */
  tally?: ReactNode;
  /** Compact operation rows or comfortable 44px touch / 28px mouse controls. */
  density?: 'default' | 'compact' | 'comfortable';
}) {
  const ink =
    tone === 'step'
      ? `${BAND_NAME} text-white enabled:hover:text-accent-ink`
      : tone === 'thinking'
        ? 'font-bold italic tracking-[0.07em] text-thinking enabled:hover:text-dialog-hint-key'
        : tone === 'caption'
          ? 'uppercase tracking-[0.08em] text-dialog-hint enabled:hover:text-accent-ink'
          : tone === 'branch'
            ? 'font-bold text-white enabled:hover:text-accent-ink'
            : tone === 'chronology' || tone === 'execution'
              ? 'text-code-result enabled:hover:text-accent-ink'
              : 'text-footer-muted enabled:hover:text-accent-ink';
  const size =
    density === 'compact'
      ? 'relative min-h-6 text-ui mouse:text-meta after:absolute after:inset-x-0 after:-inset-y-2.5 after:-z-10 after:content-[""] mouse:after:-inset-y-0.5'
      : density === 'comfortable'
        ? 'min-h-11 text-ui mouse:min-h-7'
        : tone === 'execution'
          ? 'relative min-h-9 text-ui mouse:min-h-7 after:absolute after:inset-x-0 after:-inset-y-1 after:-z-10 after:content-[""] mouse:after:inset-y-0'
          : `min-h-8 mouse:min-h-6 ${tone === 'step' || tone === 'branch' || tone === 'thinking' ? 'text-ui' : 'text-chip'}`;
  return (
    <button
      type="button"
      data-disclosure-toggle
      aria-expanded={isOpen}
      className={`flex min-w-0 cursor-pointer select-none items-center ${alignsWithMarks ? 'gap-2' : 'gap-1.5'} text-left font-mono ${size} transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none ${tone === 'caption' ? 'w-auto' : bleed ? 'w-[calc(100%_+_0.5rem)]' : 'w-full'} ${bleed ? '-ml-2 px-2' : ''} ${ink} ${className}`}
      {...props}
    >
      {!inlineChevron && tone !== 'execution' && tone !== 'thinking' && (
        <ChevronIcon open={isOpen} className="size-3 shrink-0 opacity-70" />
      )}
      {children}
      {(inlineChevron || tone === 'execution' || tone === 'thinking') && (
        <ChevronIcon open={isOpen} className="size-3 shrink-0" />
      )}
      {tally}
    </button>
  );
}

/**
 * Transcript-sized execution name, shared by static and collapsible bands.
 * Named failure and interruption states retain their semantic ink.
 */
export function BandLabel({
  className = '',
  tone = 'default',
  children,
}: {
  className?: string;
  /** Only failure and interruption labels override the primary text color. */
  tone?: 'default' | 'err' | 'hint';
  children: ReactNode;
}) {
  const ink = tone === 'err' ? 'text-err' : tone === 'hint' ? 'text-dialog-hint' : 'text-white';
  return (
    <span className={`select-none truncate font-mono text-ui ${BAND_NAME} ${ink} ${className}`}>
      {children}
    </span>
  );
}

/**
 * Secondary metadata beside a band name: regular weight and readable touch sizing.
 */
export function BandTally({
  children,
  placement = 'inline',
}: {
  children: ReactNode;
  placement?: 'inline' | 'trailing';
}) {
  return (
    <span
      className={`font-mono font-normal tracking-normal text-ui tabular-nums text-dialog-hint mouse:text-meta ${placement === 'trailing' ? 'ml-auto min-w-0 break-words text-right' : ''}`}
    >
      {children}
    </span>
  );
}

/**
 * A checkbox with a visible square and wrapping label.
 *
 * The caller owns the selected value. This component exposes a checkbox role and
 * draws a filled, checked face without relying on color or terminal glyphs alone.
 */
export function Checkbox({
  isOn,
  className = '',
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  isOn: boolean;
  /** `bare` is a checkbox that stands alone: no frame, only the square shows the state. */
  variant?: 'row' | 'bare';
}) {
  return (
    <ChoiceRow
      {...props}
      isOn={isOn}
      role="checkbox"
      aria-checked={isOn}
      className={className}
      mark={
        <span
          className={`grid size-4 shrink-0 place-items-center border transition-colors duration-150 motion-reduce:transition-none ${
            isOn
              ? 'border-accent bg-accent text-accent-foreground'
              : 'border-field-edge bg-transparent text-transparent'
          }`}
        >
          <CheckIcon
            className={`size-3 transition-transform duration-150 motion-reduce:transition-none ${
              isOn ? 'scale-100' : 'scale-75'
            }`}
          />
        </span>
      }
    >
      {children}
    </ChoiceRow>
  );
}

/**
 * A choice row with a decorative mark and a wrapping label.
 *
 * The caller owns selection and ARIA semantics. The shared face keeps a 44px
 * touch target (28px with a mouse); long labels grow the row rather than truncate.
 * The mark box is one line of the label, so the mark stands on the first line.
 */
export function ChoiceRow({
  isOn,
  mark,
  variant = 'row',
  className = '',
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  isOn: boolean;
  /** The status glyph, decorative: the label beside it carries the meaning. */
  mark: ReactNode;
  /**
   * `row` is a framed line of a list. `card` gives a block of text more room. `bare` has
   * no frame: a choice that stands alone, where only its mark shows the state.
   */
  variant?: 'row' | 'card' | 'bare';
}) {
  const frame =
    variant === 'bare'
      ? '-ml-px w-fit max-w-full border-transparent py-1 text-white enabled:hover:text-accent-ink'
      : `w-full ${variant === 'card' ? 'px-3 py-2.5' : 'px-2.5 py-1'} ${
          isOn
            ? 'z-[1] border-accent bg-hover text-accent-ink'
            : 'border-field-edge bg-input text-white enabled:hover:text-accent-ink enabled:active:bg-hover'
        }`;
  return (
    <button
      type="button"
      className={`relative flex min-h-11 min-w-0 items-center gap-2 border text-left font-mono text-ui transition-colors duration-150 focus-visible:z-[2] focus-visible:border-accent focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed disabled:text-muted motion-reduce:transition-none mouse:min-h-7 ${frame} ${className}`}
      {...props}
    >
      <span className="flex min-w-0 items-start gap-2">
        {/* A row with no mark keeps no slot for one, or its words stand 8px in. */}
        {mark != null && (
          <span aria-hidden="true" className="flex h-[1lh] shrink-0 items-center">
            {mark}
          </span>
        )}
        <span className="min-w-0 whitespace-normal [overflow-wrap:anywhere]">{children}</span>
      </span>
    </button>
  );
}

/**
 * Choice rows as ONE list: the rows share their frame lines, so six choices read as
 * one control and not as six boxes. The chosen row stands above its neighbours, so its
 * amber frame is whole.
 */
export function ChoiceList({ children, ...props }: HTMLAttributes<HTMLDivElement>) {
  return (
    // Not `[&>*+*]`: a sibling rule without a class makes each mounted turn restyle the transcript.
    <div className="flex min-w-0 flex-col [&>*:not(:first-child)]:-mt-px" {...props}>
      {children}
    </div>
  );
}

/**
 * A short exclusive choice as one strip of joined cells. The amber fill marks the chosen
 * cell, so a cell needs no mark. The caller owns the value. On a narrow screen the cells
 * wrap and still share their frame lines.
 */
export function ChoiceSegments({
  options,
  value,
  onValueChange,
  disabled = false,
  ...props
}: Pick<HTMLAttributes<HTMLDivElement>, 'aria-label' | 'aria-labelledby' | 'aria-describedby'> & {
  options: readonly { value: string; label: string }[];
  value: string | undefined;
  onValueChange: (value: string) => void;
  disabled?: boolean;
}) {
  return (
    <div role="radiogroup" className="flex max-w-full flex-wrap pl-px pt-px" {...props}>
      {options.map((option) => {
        const isOn = option.value === value;
        return (
          <button
            key={option.value}
            type="button"
            role="radio"
            aria-checked={isOn}
            disabled={disabled}
            className={`relative -ml-px -mt-px flex min-h-11 min-w-16 items-center justify-center border px-3 font-mono text-ui transition-colors duration-150 focus-visible:z-[2] focus-visible:border-accent focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed disabled:opacity-45 motion-reduce:transition-none mouse:min-h-7 ${
              isOn
                ? 'z-[1] border-accent bg-accent text-accent-foreground'
                : 'border-field-edge bg-input text-white enabled:hover:text-accent-ink enabled:active:bg-hover'
            }`}
            onClick={() => onValueChange(option.value)}
          >
            {option.label}
          </button>
        );
      })}
    </div>
  );
}

const LAYOUT_GAP: Record<ViewGap, string> = {
  none: '0px', xs: '0.25rem', sm: '0.5rem', md: '1rem', lg: '1.5rem',
};
const GRID_TRACK: Record<ViewSize, string> = { xs: '10rem', sm: '14rem', md: '18rem', lg: '24rem' };
const GRID_COLUMN_LIMIT = Math.max(...viewSchema.$defs.component.oneOf.flatMap(({ properties }) => {
  const maximum = properties?.type?.const === 'grid' ? properties.columns?.maximum : undefined;
  return typeof maximum === 'number' ? [maximum] : [];
}));

export function viewFlexChildClass(direction: ViewFlexLayout['direction'] | undefined, type: string, isGrowing?: boolean) {
  if (direction !== 'row') return 'min-w-0';
  if (['button', 'toggle', 'menu', 'badge', 'status'].includes(type)) {
    return `${isGrowing ? 'grow ' : ''}min-w-max shrink-0 whitespace-nowrap`;
  }
  if (isGrowing) return 'min-w-0 flex-1';
  if (['plaintext', 'password', 'multiline', 'number'].includes(type)) return 'min-w-0';
  return 'max-w-full shrink-0';
}

export function ViewFlex({
  direction = 'column', is_wrapping, gap = 'md', align = 'stretch', justify = 'start',
  className = '', style, ...props
}: HTMLAttributes<HTMLDivElement> & Partial<ViewFlexLayout>) {
  const scrolls = direction === 'row' && !is_wrapping;
  const main = justify === 'between' ? 'space-between' : justify === 'start' || justify === 'end' ? `flex-${justify}` : justify;
  return (
    <div
      {...props}
      data-view-layout="flex"
      className={`flex min-w-0 [overflow-wrap:anywhere] ${scrolls ? 'overflow-x-auto' : ''} ${className}`}
      style={{
        ...style,
        flexDirection: direction,
        flexWrap: is_wrapping ? 'wrap' : 'nowrap',
        gap: LAYOUT_GAP[gap],
        alignItems: align === 'start' || align === 'end' ? `flex-${align}` : align,
        justifyContent: scrolls && (justify === 'center' || justify === 'end') ? `safe ${main}` : main,
      }}
    />
  );
}

export function ViewGrid({
  columns = GRID_COLUMN_LIMIT, min_width = 'md', gap = 'md', className = '', style, ...props
}: HTMLAttributes<HTMLDivElement> & ViewGridLayout) {
  const space = LAYOUT_GAP[gap];
  const minimum = GRID_TRACK[min_width];
  const width = `max(${minimum}, calc((100% - ${columns - 1} * ${space}) / ${columns}))`;
  return (
    <div
      {...props}
      data-view-layout="grid"
      className={`grid min-w-0 items-start [overflow-wrap:anywhere] [&>*]:min-w-0 ${className}`}
      style={{ ...style, gap: space, gridTemplateColumns: `repeat(auto-fill, minmax(min(100%, ${width}), 1fr))` }}
    />
  );
}

export function ViewSection({ label, description, icon, children }: {
  label?: string; description?: string; icon?: ReactNode; children: ReactNode;
}) {
  const heading = useId();
  return (
    <section aria-labelledby={label ? heading : undefined} className="min-w-0 space-y-3 rounded-none border border-edge-strong bg-panel px-4 py-3">
      {(label || icon || description) && (
        <header className="space-y-0.5">
          {label ? <h3 id={heading} className="flex items-center gap-2 text-body font-semibold text-white">{icon}{label}</h3> : icon}
          {description && <p className="text-ui text-dialog-hint">{description}</p>}
        </header>
      )}
      {children}
    </section>
  );
}

/**
 * THE ONE MOTION OF A FOLD. A chevron's body grows from its top and shrinks back, so a
 * press shows motion, not a jump. The body mounts at its open and leaves when the close
 * motion ends; while it closes it is inert. `isKept` holds a closed body mounted and
 * hides it at once: a machine that goes offline keeps its running sign-in. `onOpened`
 * runs when the open motion ends.
 *
 * The height is an animation, not a transition of the layout, so rows that arrive while
 * it runs (a project's first page, a team's agents) cannot make it jump: the motion turns
 * toward the new height from where it stands. Rows that arrive within `FOLD_SETTLE_MS` of
 * the open grow the same way. Later growth, such as streamed output, is not delayed.
 */
const FOLD_MS = 200;
const FOLD_EASE = 'cubic-bezier(0.22,0.61,0.36,1)';
const FOLD_SETTLE_MS = 1000;

export function Fold({ isOpen, id, isKept = false, className = '', onOpened, children }: {
  isOpen: boolean; id?: string; isKept?: boolean; className?: string; onOpened?: () => void;
  /** A function renders only while the body is mounted. */
  children: ReactNode | (() => ReactNode);
}) {
  const ref = useRef<HTMLDivElement>(null);
  const bodyRef = useRef<HTMLDivElement>(null);
  const motion = useRef<Animation | null>(null);
  const wasOpen = useRef(isOpen);
  const [isMounted, setMounted] = useState(isOpen);
  if (isOpen && !isMounted) setMounted(true);
  // The latest callback, so a new one each render does not restart the motion or its window.
  const opened = useRef(onOpened);
  useLayoutEffect(() => {
    opened.current = onOpened;
  });
  // Moves the fold from the height on screen to `to`, and ends where the layout says.
  const move = useCallback((start: number, end: number, isOpening: boolean) => {
    const fold = ref.current;
    motion.current?.cancel();
    motion.current = null;
    if (!fold || typeof fold.animate !== 'function') return false;
    // Only the part on screen moves. A tall body under the window edge snaps there unseen,
    // so its visible rows take the whole motion instead of one frame.
    const seen = Math.max(0, (fold.ownerDocument.defaultView?.innerHeight ?? Infinity) - fold.getBoundingClientRect().top);
    const from = Math.min(start, seen);
    const to = Math.min(end, seen);
    if (Math.abs(to - from) < 1) return false;
    if (fold.ownerDocument.defaultView?.matchMedia?.('(prefers-reduced-motion: reduce)').matches) return false;
    const animation = fold.animate([{ height: `${from}px` }, { height: `${to}px` }], { duration: FOLD_MS, easing: FOLD_EASE });
    motion.current = animation;
    animation.addEventListener('finish', () => {
      if (motion.current !== animation) return;
      motion.current = null;
      if (isOpening) opened.current?.();
      else setMounted(false);
    });
    return true;
  }, []);
  useLayoutEffect(() => {
    const fold = ref.current;
    const body = bodyRef.current;
    if (!fold || !body || wasOpen.current === isOpen) return;
    wasOpen.current = isOpen;
    const full = body.getBoundingClientRect().height;
    // A running motion holds the height on screen; without one, the fold was at rest.
    const from = motion.current ? fold.getBoundingClientRect().height : isOpen ? 0 : full;
    if (!move(from, isOpen ? full : 0, isOpen)) {
      if (isOpen) opened.current?.();
      else setMounted(false);
    }
  }, [isOpen, move]);
  useEffect(() => {
    const fold = ref.current;
    const body = bodyRef.current;
    if (!isOpen || !fold || !body || typeof ResizeObserver === 'undefined') return;
    const openedAt = performance.now();
    let height = body.getBoundingClientRect().height;
    const observer = new ResizeObserver(() => {
      const next = body.getBoundingClientRect().height;
      const isSettling = performance.now() - openedAt < FOLD_SETTLE_MS;
      if (Math.abs(next - height) >= 1 && (motion.current || (isSettling && next > height))) {
        move(fold.getBoundingClientRect().height, next, true);
      }
      height = next;
    });
    observer.observe(body);
    return () => observer.disconnect();
  }, [isOpen, move]);
  const isShown = isMounted || isKept;
  return (
    <div
      ref={ref}
      id={id}
      aria-hidden={!isOpen}
      inert={!isOpen}
      hidden={!isOpen && isKept}
      // `clip`, not `hidden`: a sticky heading inside still sticks to the page's scroller.
      className={`overflow-clip ${isOpen ? '' : 'h-0'}`}
    >
      <div ref={bodyRef} className={className}>{isShown && (typeof children === 'function' ? children() : children)}</div>
    </div>
  );
}

export function ViewCollapsible({ label, description, icon, isOpen, onToggle, children }: {
  label: ReactNode; description?: string; icon?: ReactNode; isOpen: boolean;
  onToggle: () => void; children: ReactNode;
}) {
  const id = useId();
  return (
    <div className="min-w-0 rounded-none border border-edge-strong">
      <Disclosure aria-controls={id} isOpen={isOpen} inlineChevron tone="branch" density="comfortable" className="justify-between px-4 py-3 [&>svg:last-child]:mt-0.5 [&>svg:last-child]:self-start" onClick={onToggle}>
        <span className="min-w-0">
          <span className="flex items-center gap-2">{icon}{label}</span>
          {description && <span className="block text-ui font-normal text-dialog-hint">{description}</span>}
        </span>
      </Disclosure>
      <Fold id={id} isOpen={isOpen} className="border-t border-edge-strong px-4 py-3">{children}</Fold>
    </div>
  );
}

export function ToggleGroup({ options, value, isMultiple, disabled, onToggle, ...props }: {
  options: readonly { value: string; label: string; icon?: ReactNode }[];
  value: string | string[] | undefined;
  isMultiple?: boolean;
  disabled?: boolean;
  onToggle: (value: string) => void;
} & Pick<HTMLAttributes<HTMLDivElement>, 'id' | 'aria-label' | 'aria-labelledby' | 'aria-describedby' | 'aria-invalid' | 'aria-required'>) {
  const selected = (option: string) => Array.isArray(value) ? value.includes(option) : value === option;
  const [tabStop, setTabStop] = useState<string>();
  const selectedOption = options.find((option) => selected(option.value));
  const current = options.find((option) => option.value === tabStop) ?? selectedOption ?? options[0];
  return (
    <div
      {...props}
      role={isMultiple ? 'group' : 'radiogroup'}
      className="flex min-w-0 max-w-full flex-wrap pl-px [&>*]:max-w-full"
      onKeyDown={(event) => {
        if (disabled || !(event.target instanceof HTMLButtonElement)) return;
        const buttons = [...event.currentTarget.querySelectorAll('button')];
        const at = buttons.indexOf(event.target);
        const step = event.key === 'ArrowRight' || event.key === 'ArrowDown' ? 1 : event.key === 'ArrowLeft' || event.key === 'ArrowUp' ? -1 : 0;
        const next = step ? (at + step + buttons.length) % buttons.length : event.key === 'Home' ? 0 : event.key === 'End' ? buttons.length - 1 : -1;
        if (next < 0) return;
        event.preventDefault();
        event.stopPropagation();
        buttons[next]?.focus();
      }}
    >
      {options.map((option) => {
        const on = selected(option.value);
        return (
          <button
            key={option.value}
            type="button"
            role={isMultiple ? undefined : 'radio'}
            aria-checked={isMultiple ? undefined : on}
            aria-pressed={isMultiple ? on : undefined}
            aria-label={option.icon ? option.label : undefined}
            title={option.icon ? option.label : undefined}
            tabIndex={isMultiple || option === current ? undefined : -1}
            onFocus={isMultiple ? undefined : () => setTabStop(option.value)}
            disabled={disabled}
            onClick={() => onToggle(option.value)}
            className={`relative -ml-px inline-flex h-8 min-w-0 items-center justify-center border px-2.5 font-mono text-ui rounded-none focus-visible:z-[2] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:opacity-45 mouse:h-7 ${on ? 'z-[1] border-accent bg-accent text-accent-foreground' : 'border-field-edge bg-input text-white enabled:hover:text-accent-ink'}`}
          >
            {option.icon ?? <span className="truncate">{option.label}</span>}
          </button>
        );
      })}
    </div>
  );
}

/** Shared section typography; callers keep plain text or inline Markdown semantics. */
export function ViewHeading({
  level = 3,
  children,
}: {
  level?: 1 | 2 | 3 | 4 | 5 | 6;
  children: ReactNode;
}) {
  const Heading = `h${level}` as 'h1' | 'h2' | 'h3' | 'h4' | 'h5' | 'h6';
  return (
    <Heading
      className={`font-mono font-bold text-white ${level === 1 ? 'text-head' : level === 2 ? 'text-subhead' : 'text-title'}`}
    >
      {children}
    </Heading>
  );
}

/** Readable view prose; use a div when the caller supplies block Markdown. */
export function ViewParagraph({
  as: Tag = 'p',
  children,
}: {
  as?: 'p' | 'div';
  children: ReactNode;
}) {
  return <Tag className={`font-mono text-body text-white ${PROSE}`}>{children}</Tag>;
}

/**
 * THE BAND'S LEADING EDGE: a stretched, notch-aware column carrying one glyph.
 *
 * The phone's way back from a session and the desk's list toggle both stand here. It
 * is not an `IconButton`: an icon button is a box inside a row, and this one IS the
 * row's left edge, so it owns the safe area the phone puts outside the paper and grows
 * with the band's height.
 *
 * It is INK on the band's own paper, never a plate. `--dialog-title` IS the accent in
 * `blockether-dark`, so a filled way-out painted a yellow block into the navigation
 * bar — above the title it leads, and beside a composer send wearing that same token,
 * which is two filled accents on one screen and a bar outranking its own screen. A bar
 * carries navigation, and navigation is a glyph in the page's ink.
 */
export const BAND_EDGE_CLASS = `${iconControlClass} grid w-[calc(2.75rem+env(safe-area-inset-left))] shrink-0 place-items-center bg-transparent pl-[env(safe-area-inset-left)] text-white transition-[color,transform,translate,scale,rotate] duration-150 enabled:hover:text-accent-ink active:scale-[0.96] motion-reduce:transition-none mouse:w-[calc(2.5rem+env(safe-area-inset-left))]`;

/**
 * THE DESK'S WAY BACK TO THE LIST, and it stands where the phone's arrow does.
 *
 * On a desk the session list is a column beside the transcript, so a session has
 * nothing to go back to — but the column can be put away to read wide, and this is
 * the ONE way to it. It wears the phone's way back, `BAND_EDGE_CLASS`, with a panel glyph
 * in it, so it sits at the seam between the list and the pane it toggles and keeps
 * its place whether the list is up or away. In the app bar, beside the mark, it read
 * as a piece of the logo; at the pane's edge it reads as what it is.
 */
export function SidebarToggle({
  isShown,
  className = '',
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & { isShown: boolean }) {
  const label = isShown ? 'Hide the session list' : 'Show the session list';
  return (
    <button
      type="button"
      aria-label={label}
      title={label}
      aria-expanded={isShown}
      className={`${BAND_EDGE_CLASS} ${className}`}
      {...props}
    >
      <SidebarIcon className="size-4" aria-hidden />
    </button>
  );
}

/**
 * A ROW OF A COMPLETION LIST, and there is only one of it.
 *
 * `@file` and `/command` are the same gesture answered twice, and they were the
 * same forty classes written twice — including the one that matters and is easy
 * to forget: the mousedown default is CANCELLED, because a completion list must
 * not take the caret out of the composer it is completing. That is behaviour, so
 * it belongs to the control and not to whoever remembers it.
 *
 * `isActive` is the keyboard's position in the list, which is why it is the
 * app's amber and not a hover: a finger and an arrow key are pointing at two
 * different rows and the reader has to be able to tell which is which.
 */
export function OptionRow({
  isActive = false,
  className = '',
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & { isActive?: boolean }) {
  return (
    <button
      type="button"
      role="option"
      aria-selected={isActive}
      onMouseDown={(event) => event.preventDefault()}
      className={`grid min-h-9 w-full gap-3 border-t border-edge px-3 py-1.5 text-left transition-colors duration-150 motion-reduce:transition-none ${
        isActive
          ? 'bg-accent text-accent-foreground'
          : 'text-dialog-foreground enabled:hover:text-accent-ink'
      } ${className}`}
      {...props}
    >
      {children}
    </button>
  );
}

/**
 * A TAP IS THE PRESS, because iOS does not always finish one as a `click`.
 *
 * WKWebView turns a touch into a click through its own synthetic-click path,
 * and that path can decide the tap was a hover and dispatch none — reported as
 * "in a new session the send does nothing; tap the top so the keyboard hides,
 * tap send again and it works". The composer stood above the keyboard the whole
 * time and the button flashed under the finger, so the touch reached this
 * control and only the click was missing. Pointer events are raised from the
 * touch itself, so the press is read there and the click that may or may not
 * follow the SAME gesture is swallowed. A mouse and a keyboard still arrive as
 * a click; a finger that slid off the control still releases nothing, which is
 * exactly what a click would have done.
 */
/** The longest wait for the click that echoes a press read on release. */
const TAP_ECHO_MS = 1000;

function useTapPress(
  onPress: ((event: MouseEvent<HTMLButtonElement>) => void) | undefined,
  isDisabled: boolean,
  onPointerDown?: (event: PointerEvent<HTMLButtonElement>) => void,
  onPointerUp?: (event: PointerEvent<HTMLButtonElement>) => void,
) {
  const gesture = useRef<'idle' | 'down' | 'pressed'>('idle');
  // When the press read on release is echoed by a click, that click comes at once. A
  // press that disables the control gets no click at all, and iOS can drop it, so an
  // old press must not swallow the next real click, such as a key or an app shortcut.
  const pressedAt = useRef(0);
  useEffect(() => {
    if (isDisabled) gesture.current = 'idle';
  }, [isDisabled]);
  const isOver = (event: PointerEvent<HTMLButtonElement>) => {
    const box = event.currentTarget.getBoundingClientRect();
    return (
      event.clientX >= box.left &&
      event.clientX <= box.right &&
      event.clientY >= box.top &&
      event.clientY <= box.bottom
    );
  };
  return {
    onPointerDown: (event: PointerEvent<HTMLButtonElement>) => {
      onPointerDown?.(event);
      gesture.current = 'down';
    },
    onPointerUp: (event: PointerEvent<HTMLButtonElement>) => {
      onPointerUp?.(event);
      // A release that did not start here is no press at all: `click` only
      // fires when one element saw both halves of the gesture.
      if (gesture.current !== 'down') return;
      // Anything refused here falls back to the click, if one comes.
      gesture.current = 'idle';
      if (isDisabled || event.button !== 0 || event.defaultPrevented) return;
      // A touch is captured by whatever was pressed, so the coordinates are the
      // only thing that says the finger left the control before it lifted.
      if (!isOver(event)) return;
      gesture.current = 'pressed';
      pressedAt.current = event.timeStamp;
      onPress?.(event);
    },
    onClick: (event: MouseEvent<HTMLButtonElement>) => {
      const isEcho = gesture.current === 'pressed' && event.timeStamp - pressedAt.current < TAP_ECHO_MS;
      gesture.current = 'idle';
      if (isEcho) return;
      onPress?.(event);
    },
  };
}
/**
 * THE COMPOSER'S OWN CONTROLS, and there is one of them.
 *
 * Attach, dictate, send, stop: four boxes in one strip that were written four
 * times, and they had drifted apart in the only dimension a strip is read in —
 * two were 32×28 with a `mouse:` step, the send was a 32px square, the stop had
 * no rhythm at all. They also each re-spelled the same transition list and the
 * same `active:scale-[0.94]`, and none of them had a focus ring.
 *
 * Every tone is a bare glyph in the same 32px / 28px layout box. Intent changes
 * the ink, never an enclosing border or circular fill. Overlays keep a full
 * 44px target; strip controls carry invisible reach for touch — 44px tall, the
 * strip's own padding, and one pitch wide: the 32px box plus the strip's 4px
 * gap, so adjacent reaches tile instead of swallowing each other's press.
 *
 * The PRESS itself is `useTapPress` above: this strip is tapped with the
 * keyboard up more than anything else in the app, and on iOS a tap is not
 * reliably a `click`.
 */
/**
 * iOS selects the text NEAR a long press, so a finger that drifts off a held
 * control paints the page blue. `select-none` on the control does not stop
 * this; only a page that selects nothing does. A touch press makes the page
 * unselectable, and the lift gives it back a moment later, because WebKit can
 * still start a selection just after the finger lifts.
 */
const PRESS_SELECTION_RELEASE_MS = 300;
let pressSelectionRelease: ReturnType<typeof setTimeout> | undefined;

function holdPageSelection(event: PointerEvent<HTMLElement>) {
  if (event.pointerType === 'mouse') return;
  const root = document.documentElement;
  clearTimeout(pressSelectionRelease);
  root.setAttribute('data-press-hold', '');
  const release = () => {
    window.removeEventListener('pointerup', release, true);
    window.removeEventListener('pointercancel', release, true);
    clearTimeout(pressSelectionRelease);
    pressSelectionRelease = setTimeout(() => root.removeAttribute('data-press-hold'), PRESS_SELECTION_RELEASE_MS);
  };
  window.addEventListener('pointerup', release, true);
  window.addEventListener('pointercancel', release, true);
}

export function ComposerButton({
  label,
  tone = 'quiet',
  isHolding = false,
  className = '',
  children,
  disabled = false,
  onClick,
  onPointerDown,
  onPointerUp,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  /** Icon-only, so the name is not optional. */
  label: string;
  tone?: 'quiet' | 'send' | 'stop' | 'recording';
  /**
   * A press-and-hold is UNDERWAY. The paper rises through the button for as
   * long as the switch takes, so the gesture reports itself while it happens
   * instead of only when it lands — the one confirmation available to an app
   * with no haptics.
   */
  isHolding?: boolean;
}) {
  const press = useTapPress(
    onClick,
    disabled,
    (event) => {
      holdPageSelection(event);
      onPointerDown?.(event);
    },
    onPointerUp,
  );
  const frame =
    'size-8 after:absolute after:left-1/2 after:top-1/2 after:h-11 after:w-9 after:-translate-x-1/2 after:-translate-y-1/2 after:content-[""] mouse:size-7 mouse:after:content-none';
  const face = {
    quiet: 'text-dialog-hint enabled:hover:text-dialog-hint-key disabled:text-muted',
    recording: 'animate-pulse text-err-ink disabled:text-muted motion-reduce:animate-none',
    send: 'text-accent-ink enabled:hover:text-white disabled:scale-100 disabled:text-muted',
    stop: 'text-err-ink starting:scale-90 starting:opacity-0',
  }[tone];
  return (
    <button
      type="button"
      aria-label={label}
      disabled={disabled}
      {...press}
      className={`${iconControlClass} grid shrink-0 place-items-center bg-transparent transition-[background-color,color,opacity,transform,translate,scale,rotate] duration-150 active:scale-[0.94] motion-reduce:transition-none ${frame} ${face} ${className}`}
      {...props}
    >
      {isHolding && (
        <span aria-hidden="true" className="pointer-events-none absolute inset-0 overflow-hidden">
          <span className="absolute inset-0 origin-bottom scale-y-100 bg-accent/30 transition-transform duration-[450ms] ease-linear starting:scale-y-0 motion-reduce:hidden" />
        </span>
      )}
      <span className="relative grid place-items-center">{children}</span>
    </button>
  );
}

/**
 * WHAT THIS TURN WILL RUN AS, and there is only one of it.
 *
 * The line under the composer reports the model and the reasoning level, and
 * both are pressable: the model opens a list, and so does the reasoning level unless
 * simplified thinking modes step it with one tap. They are the same small
 * caps at the same size and they had two different hovers, so the strip read as
 * one label beside one button. `isPicker` is the only difference that survived —
 * the dotted rule under the word that OPENS something.
 *
 * A chip that reports a LEVEL leads with its mark, so the row lays its children
 * out itself: `inline-flex` with one gap, and the caller passes a word.
 * Compact response controls tighten desktop tracking and icons without reducing
 * label size or press targets. `isFlush` drops the leading pad, so a button that
 * follows inline text stands against it instead of a step away from it.
 */
export function MetaButton({
  isPicker = false,
  isFlush = false,
  density = 'default',
  className = '',
  children,
  disabled = false,
  onClick,
  onPointerDown,
  onPointerUp,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  isPicker?: boolean;
  density?: 'default' | 'compact';
  isFlush?: boolean;
}) {
  const press = useTapPress(onClick, disabled, onPointerDown, onPointerUp);
  return (
    <button
      type="button"
      disabled={disabled}
      {...press}
      className={`relative inline-flex min-h-8 min-w-11 items-center gap-1 ${isFlush ? 'pr-1 pl-0' : 'px-1'} py-1 text-left font-mono text-meta font-semibold uppercase tracking-normal transition-colors duration-150 after:absolute after:inset-x-0 after:-top-1.5 after:-bottom-1.5 after:content-[""] enabled:hover:text-accent-ink focus-visible:text-accent-ink focus-visible:outline-none motion-reduce:transition-none mouse:min-h-7 mouse:min-w-7 mouse:after:content-none ${
        density === 'compact'
          ? 'mouse:tracking-normal mouse:[&>svg]:size-2.5'
          : 'mouse:tracking-[0.08em]'
      } ${
        isPicker
          ? 'text-dialog-hint-key underline decoration-dialog-edge decoration-1 underline-offset-4 enabled:hover:decoration-accent'
          : 'text-dialog-hint'
      } ${className}`}
      {...props}
    >
      {children}
    </button>
  );
}

/**
 * PRESSABLE PROSE, and there is only one of it.
 *
 * A queued turn or a pasted block that opens an editor. Hover changes only the
 * foreground. `isToken` adds a dotted underline for text standing in for more.
 *
 * `isBand` is the same prose ENDING AN EXECUTION BAND: the verb that stops a run,
 * sharing its line with the state word after it. It takes the band's weight, caps
 * and tracking, and wears no face at all — a box inside a line of text reads as a
 * box — so it says it is pressable by underlining itself under the pointer. The
 * 44px touch reach lives in a pseudo-element, leaving the row its own height. It takes
 * the band's ink too (`text-current`), as `CloseButton` does: the page's ink was
 * almost invisible on the queue's dark title band.
 *
 * `isCaption` is the same prose standing INSIDE a caption — a project header's arrival,
 * beside the total it interrupts. A caption drops to the step a band counts in under a
 * pointer, so prose left at the body's step would end that run a size too large and off
 * the baseline of the words it belongs to.
 *
 * `isTally` is the same prose ENDING A TALLY: the live control after the counts of a
 * closed digest row. It sets no size and no ink, so it takes both from the `BandTally`
 * around it, and it underlines itself under the pointer. Its 44px touch reach lives in a
 * pseudo-element, as for `isBand`.
 */
export function TextButton({
  isToken = false,
  isBand = false,
  isCaption = false,
  isTally = false,
  className = '',
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  isToken?: boolean;
  isBand?: boolean;
  isCaption?: boolean;
  isTally?: boolean;
}) {
  const face = isBand
    ? 'relative select-none whitespace-nowrap font-bold uppercase tracking-[0.06em] text-current after:absolute after:inset-x-0 after:-inset-y-3.5 after:content-[""] enabled:hover:underline focus-visible:underline disabled:opacity-60 mouse:after:content-none'
    : isTally
      ? 'relative select-none whitespace-nowrap after:absolute after:inset-x-0 after:-inset-y-3.5 after:content-[""] enabled:hover:underline focus-visible:underline mouse:after:content-none'
      : `px-1 text-dialog-foreground enabled:hover:text-accent-ink focus-visible:bg-hover ${
          isToken ? 'truncate underline decoration-dotted underline-offset-2' : ''
        }`;
  const size = isTally ? '' : isCaption ? 'text-ui mouse:text-chip' : 'text-ui';
  return (
    <button
      type="button"
      className={`min-w-0 text-left font-mono ${size} transition-colors duration-150 focus-visible:outline-none disabled:cursor-not-allowed motion-reduce:transition-none ${face} ${className}`}
      {...props}
    >
      {children}
    </button>
  );
}

/**
 * WHETHER THE CHOICES AROUND THIS ONE STAND INSIDE A NESTED CLUSTER.
 *
 * `SettingsChoiceGroup` owns the depth of what it holds, so a cell ASKS the cluster it
 * stands in instead of taking a prop every call site would have to keep in step with the
 * group it is already written inside.
 */
const IsNestedChoice = createContext(false);
/**
 * ONE VALUE OF A SETTING, and there is only one of it.
 *
 * Theme, where a session starts: a segmented grid where
 * every cell is one of the values and exactly one of them is yours. Three
 * hand-spelled copies of it had already drifted apart in height and gap.
 *
 * It is a CELL and not a `ChoiceRow`, and the difference is real rather than
 * cosmetic: the grid draws the hairlines (`gap-px` over `bg-edge`), so a
 * cell that framed itself would double every line in the grid. A `ChoiceRow`
 * stands on its own and brings its own frame. Selection is the amber FILL here,
 * as it is on every other segmented thing in the app (`Chip`, `MachineTab`,
 * `OptionRow`), and the glyph is `dialogs/choice-mark`'s own `●`/`○` — one of
 * these is the answer, never several.
 *
 * A LEAF SPENDS ONE LINE. Reported over the open TTS panel: ten full-bleed bars of
 * the same height, each carrying the same two lines of capitals, read as a shutter
 * rather than a list — and the choice that OWNED the voices under it weighed exactly
 * as much as its own children. A cell with nothing nested beneath it takes `isLeaf`:
 * the name leads, its quiet meta trails on the same line, and the row gives back a
 * line of height. The two-line stack is what a cell keeps when it owns the cluster
 * that follows, and when it is one column of a segmented grid (speech rate), where
 * there is no width for a trailing meta.
 *
 * A NAME CAN BE THE WHOLE FACT, and then the cell takes no `sub` at all. Every theme is
 * called `Blockether Light`, `Solarized Dark`, `Vis Light`, so a trailing `light`/`dark`
 * restated the last word of its own row down the whole list and answered nothing. Left
 * out, the row is the name and its mark, and the mark takes the edge the meta held.
 *
 * DEPTH IS NOT THE CELL'S OWN DECISION. Inside a nested `SettingsChoiceGroup` its content
 * steps one notch right — the second channel that draws the tree — while the row itself
 * stays full-bleed, because the row is a thumb target and the panel edge is where a thumb
 * lands.
 */
export function ChoiceCell({
  title,
  sub,
  isSelected,
  isLeaf = false,
  showSelectionMark = true,
  variant = 'cell',
  leadingAction,
  className = '',
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  title: string;
  /**
   * The quiet word beside or under the name — a voice's language, a rate's word. Left out when
   * the name already carries it.
   */
  sub?: string;
  isSelected: boolean;
  /** Nothing nests under this choice: one line, with `sub` trailing instead of stacked. */
  isLeaf?: boolean;
  /** Hide the choice glyph when an adjacent action occupies its trailing place. */
  showSelectionMark?: boolean;
  /** List rows share the panel's paper and heading inset; cells retain the input surface. */
  variant?: 'cell' | 'list';
  /**
   * An independent, borderless icon action before the value's name. Its compact
   * fixed-width cell preserves the choice's breathing room without a dividing rule.
   */
  leadingAction?: {
    label: string;
    icon: ReactNode;
    disabled?: boolean;
    onClick: () => void;
  };
}) {
  const isNested = useContext(IsNestedChoice);
  const fill = isSelected
    ? 'bg-accent text-accent-foreground'
    : `${variant === 'list' ? 'bg-panel' : 'bg-input'} text-white enabled:hover:text-accent-ink`;
  const choice = (
    <button
      type="button"
      aria-pressed={isSelected}
      className={`flex min-w-0 items-center gap-3 text-left transition-[background-color,color,transform,translate,scale,rotate] duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent active:scale-[0.99] disabled:opacity-45 motion-reduce:transition-none ${
        isNested
          ? leadingAction
            ? 'pl-3 pr-3'
            : 'pl-6 pr-3'
          : leadingAction
            ? 'pl-3 pr-3'
            : variant === 'list'
              ? 'px-3 sm:px-4'
              : 'px-3'
      } ${isLeaf ? 'min-h-11 mouse:min-h-8' : 'min-h-11 justify-between py-2 mouse:min-h-9'} ${fill} ${className}`}
      {...props}
    >
      {isLeaf ? (
        <>
          <Text variant="option" tone="inherit" className="min-w-0 truncate">
            {title}
          </Text>
          {sub && (
            <Text
              variant="meta"
              tone={isSelected ? 'inherit' : 'default'}
              className="ml-auto min-w-0 truncate"
            >
              {sub}
            </Text>
          )}
        </>
      ) : (
        <span className="min-w-0">
          <Text variant="option" tone="inherit" className="block truncate">
            {title}
          </Text>
          {sub && (
            <Text
              variant="meta"
              tone={isSelected ? 'inherit' : 'default'}
              className="block truncate"
            >
              {sub}
            </Text>
          )}
        </span>
      )}
      {showSelectionMark && (
        <span className={`shrink-0 font-mono text-ui${sub ? '' : ' ml-auto'}`} aria-hidden="true">
          {isSelected ? '●' : '○'}
        </span>
      )}
    </button>
  );
  if (!leadingAction) return choice;

  return (
    <div className="grid min-w-0 grid-cols-[2.5rem_minmax(0,1fr)]">
      <button
        type="button"
        aria-label={leadingAction.label}
        disabled={leadingAction.disabled}
        onClick={leadingAction.onClick}
        className={`${iconControlClass} grid min-h-11 place-items-center transition-[background-color,color,transform,translate,scale,rotate] duration-150 active:scale-[0.99] disabled:opacity-45 motion-reduce:transition-none mouse:min-h-8 ${fill}`}
      >
        {leadingAction.icon}
      </button>
      {choice}
    </div>
  );
}

/**
 * One engine row with separate selection and settings controls.
 *
 * The status follows the name on one line. The selected fill shows the choice without dots.
 * Both controls keep the selected fill. Touch targets keep a minimum height of 44 pixels.
 */
export function SettingsChoiceDisclosure({
  title,
  sub,
  isSelected,
  isOpen,
  controls,
  onSelect,
  onToggle,
}: {
  title: string;
  sub: string;
  isSelected: boolean;
  isOpen: boolean;
  controls: string;
  onSelect: () => void;
  onToggle: () => void;
}) {
  return (
    <div className="grid grid-cols-[minmax(0,1fr)_2.75rem] mouse:grid-cols-[minmax(0,1fr)_2.5rem]">
      <ChoiceCell
        title={title}
        sub={sub}
        aria-label={`${title} ${sub}`}
        isSelected={isSelected}
        isLeaf
        showSelectionMark={false}
        onClick={onSelect}
      />
      <button
        type="button"
        aria-label={`Settings for ${title}`}
        aria-expanded={isOpen}
        aria-controls={controls}
        onClick={onToggle}
        className={`${iconControlClass} grid min-h-11 w-11 place-items-center transition-[background-color,color] duration-150 active:bg-accent-2 motion-reduce:transition-none mouse:min-h-8 mouse:w-10 ${
          isSelected
            ? 'bg-accent text-accent-foreground'
            : 'bg-input text-dialog-hint enabled:hover:text-white'
        }`}
      >
        <ChevronIcon open={isOpen} className="size-3 shrink-0" />
      </button>
    </div>
  );
}

/**
 * A NAMED CLUSTER OF SETTINGS CHOICES, distinct from its neighbouring clusters.
 *
 * Depth is DRAWN, never spent as empty space. A nested cluster used to indent its whole
 * body, so its rows stood a step in from the left while still reaching the right edge: a
 * pale gutter down one side that nothing closed at the bottom. Rows stay full-bleed because
 * the hairlines belong to the parent grid. The heading and, through `IsNestedChoice`, every
 * cell's content move one notch right while the rows remain full-width thumb targets.
 *
 * The heading stays on the panel's paper rather than becoming a filled band. Its lower
 * hairline separates the name from the controls, while the nested cluster's top rule, left
 * rail and full-width foot make every boundary explicit. Nested groups use the panel's structural ink.
 * A framed top-level group uses a soft grey border and heading separator instead.
 */
export function SettingsChoiceGroup({
  label,
  isNested = false,
  isFramed = false,
  children,
}: {
  label: string;
  isNested?: boolean;
  /** Give a top-level group a soft grey frame and a heading divider. */
  isFramed?: boolean;
  children: ReactNode;
}) {
  const headingId = useId();
  return (
    <section
      role="group"
      aria-labelledby={headingId}
      className={`min-w-0 ${
        isNested
          ? 'border-l border-t border-edge-strong bg-panel'
          : isFramed
            ? 'border border-edge-strong'
            : ''
      }`}
    >
      <header
        className={`flex min-h-6 items-center bg-panel pb-1.5 pt-3 ${
          isNested
            ? 'border-b border-edge-strong pl-6 pr-3'
            : isFramed
              ? 'border-b border-edge-strong px-3'
              : 'px-3'
        }`}
      >
        <Text as="h4" variant="section" id={headingId}>
          {label}
        </Text>
      </header>
      <IsNestedChoice.Provider value={isNested}>{children}</IsNestedChoice.Provider>
      {isNested && <div className="h-px w-full bg-edge-strong" />}
    </section>
  );
}

/**
 * One centered row for a settings heading and its trailing control.
 *
 * THE BAND ENDS ON THE GUTTER. Its switch and disclosure chevron stop at
 * the same edge as the row chevrons below. An add mark keeps a 32px action
 * box for touch but uses `align="trailing"` to place its glyph over the
 * chevrons without narrowing long row names or their values.
 *
 * A disclosure makes the whole header the button. With an action as well, the fold
 * button lies under the whole band and the action stands above it, so a press on the
 * switch or add mark never folds the band. The chevron then follows the action.
 */
export function SettingsHeader({
  children,
  action,
  disclosure,
}: {
  children: ReactNode;
  action?: ReactNode;
  disclosure?: {
    isOpen: boolean;
    onToggle: () => void;
    label: string;
  } | null;
}) {
  const layout = 'flex min-h-11 min-w-0 items-center gap-3 px-3 py-1 sm:px-4 mouse:min-h-10';
  const content = (
    <>
      {children}
      {/* The band's full height keeps a switch's cell tall. Switches and bare
          chevrons end on the gutter; icon actions move their glyphs onto the
          chevron rail while retaining the full touch box. */}
      <span className="-my-1 flex shrink-0 items-center justify-end self-stretch empty:hidden">
        {disclosure ? <ChevronIcon open={disclosure.isOpen} className="size-3" /> : action}
      </span>
    </>
  );
  if (disclosure && action) {
    return (
      <div className={`${layout} relative`}>
        <button
          type="button"
          aria-label={disclosure.label}
          aria-expanded={disclosure.isOpen}
          onClick={disclosure.onToggle}
          className="peer absolute inset-0 focus-visible:bg-hover focus-visible:outline-none"
        />
        <span className="pointer-events-none flex min-w-0 flex-auto items-center transition-colors duration-150 peer-hover:text-accent-ink motion-reduce:transition-none">
          {children}
        </span>
        <span className="relative -my-1 flex shrink-0 items-center justify-end self-stretch">{action}</span>
        <span className="pointer-events-none flex shrink-0 items-center transition-colors duration-150 peer-hover:text-accent-ink motion-reduce:transition-none">
          <ChevronIcon open={disclosure.isOpen} className="size-3" />
        </span>
      </div>
    );
  }
  return disclosure ? (
    <button
      type="button"
      aria-label={disclosure.label}
      aria-expanded={disclosure.isOpen}
      onClick={disclosure.onToggle}
      className={`${layout} w-full text-left transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none motion-reduce:transition-none`}
    >
      {content}
    </button>
  ) : (
    <div className={layout}>{content}</div>
  );
}

/**
 * A SETTINGS DIRECTION THAT OPENS its concrete choices.
 *
 * The row keeps the setting name and current value visible while closed, and the one
 * trailing chevron names the hidden list. It is a whole-row target because ASR and TTS
 * are destinations, not tiny icon actions beside inert copy.
 */
export function SettingsDisclosure({
  label,
  value,
  isOpen,
  className = '',
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  label: string;
  value: string;
  isOpen: boolean;
}) {
  return (
    <button
      type="button"
      aria-expanded={isOpen}
      className={`flex min-h-12 w-full min-w-0 items-center gap-3 px-3 py-2 text-left sm:px-4 transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent motion-reduce:transition-none mouse:min-h-10 ${className}`}
      {...props}
    >
      <span className="min-w-0 flex-1">
        <Text variant="label" tone="inherit" className="block">
          {label}
        </Text>
        <Text variant="meta" className="block truncate">
          {value}
        </Text>
      </span>
      <ChevronIcon open={isOpen} className="size-3 shrink-0 text-dialog-hint" />
    </button>
  );
}

/**
 * ON OR OFF, AND THE KNOB IS WHERE THE ANSWER IS.
 *
 * A feature toggle used to be a WORD — `ON`/`OFF` set in the same mono as the rest
 * of the app, amber when on. Reported over this dialog (paraphrased: these have to
 * be real toggles, the modern kind with the little circle in them, it is the most
 * natural thing there is): a switch is the one control a reader recognises before
 * reading it, and a settings column that spells its state out in type puts a second
 * mono word on every row to argue with the label it belongs to. So the state is
 * POSITION — knob left, knob right — and the colour only agrees with it, which is
 * also how it keeps its meaning without hue.
 *
 * 46x28 on touch and 40x24 under a pointer, with an invisible hit area providing
 * a 44px touch target and a 32px pointer target.
 *
 * Both states keep the theme foreground outline, so the accent fill never
 * hides the track boundary. The off knob uses the quieter hint foreground.
 *
 * It reports its own work — the knob pulses and `aria-busy` says so — because a
 * setting is a round trip to a gateway and a control that snaps back a second later
 * without saying why is a bug report. `role="switch"` and `aria-checked` are the
 * control's, not the caller's.
 */
export function Switch({
  label,
  isOn,
  isBusy,
  density = 'default',
  className = '',
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  /** A knob is not a name, so the name is not optional. */
  label: string;
  isOn: boolean;
  isBusy?: boolean;
  /** `compact` is 36x20 on touch and 32x18 under a pointer, for switches inside a form card. */
  density?: 'default' | 'compact';
}) {
  const isCompact = density === 'compact';
  const track = isCompact
    ? 'h-5 w-9 after:-top-3 after:-bottom-3 mouse:h-[1.125rem] mouse:w-8 mouse:after:-top-[7px] mouse:after:-bottom-[7px]'
    : 'h-7 w-[2.875rem] after:-top-2 after:-bottom-2 mouse:h-6 mouse:w-10 mouse:after:-top-1 mouse:after:-bottom-1';
  const knob = isCompact ? 'size-3.5 mouse:size-3' : 'size-[1.375rem] mouse:size-[1.125rem]';
  const onShift = isCompact
    ? 'translate-x-4 mouse:translate-x-3.5'
    : 'translate-x-[1.125rem] mouse:translate-x-4';
  return (
    <button
      type="button"
      role="switch"
      aria-label={`${label}: ${isOn ? 'on' : 'off'}`}
      aria-checked={isOn}
      aria-busy={isBusy}
      className={`relative inline-flex shrink-0 items-center rounded-none border p-0.5 transition-colors duration-150 ease-out after:absolute after:inset-x-0 after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:opacity-45 motion-reduce:transition-none ${track} ${
        isOn ? 'border-field-edge bg-accent' : 'border-field-edge bg-transparent'
      } ${className}`}
      {...props}
    >
      <span
        aria-hidden
        className={`rounded-none transition-transform duration-150 ease-out ${knob} ${
          isOn
            ? `${onShift} bg-accent-foreground`
            : 'translate-x-0 bg-dialog-hint'
        } ${isBusy ? 'animate-pulse motion-reduce:animate-none' : ''}`}
      />
    </button>
  );
}

/**
 * IS THIS DEVICE CONNECTED TO THIS MACHINE — the answer, and the verb that changes
 * it, in the one control at the end of the panel's own band.
 *
 * The notifications panel used to answer an OPERATOR's question instead: it
 * listed every push token the gateway holds, so one iPhone reinstalled three
 * times stood in it four times under four masked tokens, and the reader's own
 * question — am I connected? — survived only as the verb on a button. Reported
 * as: same device, four entries, and no way to just see whether alerts arrive.
 *
 * THE CONTROL IS THE VERB, AND NOTHING ELSE. It used to be `Switch`, whose entire
 * face is the state it is ALREADY in, standing under two lines that had just said
 * it: `Not connected`, then `<machine> will not alert this device.`, then a box
 * reading `OFF` — the same no three times over. Dropping the switch for a verb left
 * the two lines behind, and they were reported again: the panel is too big, I want
 * one Connect/Disconnect button there. `Switch` still belongs to a setting this
 * device owns outright (a feature toggle, an MCP server) where the press IS the new
 * state; this one is a round trip to a machine that can refuse, and a round trip is
 * a verb.
 *
 * THEN THE MARK BECAME THE SWITCH. Reported over the same panel (paraphrased: make
 * these buttons circles with icons and put them in the headers, the settings are too
 * big) the word became a bell in the band's trailing cell; reported again over that
 * bell (paraphrased: drop the address beside it — notifications are simply on or off,
 * so that should be a toggle too), the bell became the control every other on/off
 * setting in this dialog already wears. The round trip did not go away, it is spoken
 * by the same `isBusy` every gateway-backed toggle here uses: the knob pulses while
 * the machine is being asked. The sentence survives as the pointer's `title` —
 * `Connect notifications from <machine>` — and the machine's name rides the switch's
 * own accessible name, so the band no longer prints an address a reader already read
 * three rows above.
 */
export function NotifyConnectionSwitch({
  machine,
  isOn,
  isBusy = false,
  isChecking = false,
  disabled = false,
  onClick,
}: {
  /** The paired machine this control speaks for; it names itself in the sentence. */
  machine: string;
  isOn: boolean;
  isBusy?: boolean;
  /** Before the first answer lands, what this device is registered for is unknown. */
  isChecking?: boolean;
  disabled?: boolean;
  onClick: () => void;
}) {
  const isWaiting = isBusy || isChecking;
  // The pointer gets the whole sentence, because a switch says WHICH WAY it will go
  // and not what that means; a screen reader gets the setting's name and its state
  // from the control itself.
  const action = isChecking
    ? `Asking ${machine} whether this device is registered`
    : isOn
      ? `Disconnect notifications from ${machine}`
      : `Connect notifications from ${machine}`;
  return (
    <Switch
      label={`Notifications from ${machine}`}
      isOn={isOn}
      isBusy={isWaiting}
      title={action}
      disabled={disabled}
      onClick={onClick}
    />
  );
}

/**
 * The shared close/remove mark, without a border or a filled face in any theme.
 * A band close keeps its full-height trailing cell and ends its mark on the dialog's own
 * rail, so the ✕, the section bands beneath it and every row chevron share one trailing
 * edge. Compact row and attachment removes keep their placement and extend their touch
 * reach invisibly. Keyboard focus uses the same underline as other icon controls.
 */
export function CloseButton({
  label,
  isBand = false,
  isLeading = false,
  isStandalone = false,
  className = '',
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  /** Icon-only, so the name is not optional: "Close artifacts", "Remove notes.md". */
  label: string;
  /** This close action fills the band's final cell, including wrapped titles. */
  isBand?: boolean;
  /**
   * This band close is the FIRST cell, ruled off from the title after it. A leading way
   * out goes back to the screen under it, so it draws the back chevron, not the ✕.
   */
  isLeading?: boolean;
  /** This close action ends a compact row rather than a title band. */
  isStandalone?: boolean;
}) {
  // The leading chevron is the mark of the way to the parent session (`SessionHeader`).
  const mark = isLeading ? (
    <ChevronIcon back className="size-6" />
  ) : (
    <CloseIcon className={isStandalone ? 'size-2.5' : undefined} />
  );
  return (
    <button
      type="button"
      aria-label={label}
      title={label}
      className={`${iconControlClass} grid shrink-0 items-center bg-transparent text-current transition-colors duration-150 disabled:cursor-not-allowed disabled:opacity-40 motion-reduce:transition-none ${
        isBand
          ? isLeading
            ? 'w-12 justify-items-center self-stretch border-r border-current/20 mouse:w-9'
            : 'w-12 justify-items-end self-stretch pr-3 sm:pr-4 mouse:w-9'
          : 'size-8 justify-items-center self-center after:absolute after:left-1/2 after:top-1/2 after:size-11 after:-translate-x-1/2 after:-translate-y-1/2 after:content-[""] mouse:size-7 mouse:after:content-none'
      } ${className}`}
      {...props}
    >
      {mark}
    </button>
  );
}

/**
 * A VERB IN A BAND, and there is only one of it.
 *
 * Text actions fill the band and keep their dividing rule. Supplying `label`
 * makes the action a bare icon in a full-height, borderless touch target.
 * Keyboard focus underlines it; primary intent never adds a circle.
 *
 * A CELL WITH SOMETHING TO COMMIT WEARS THE ACCENT (`isPrimary`). The accent exists
 * only while the commit is live; a disabled cell drops it instead of dimming a false
 * promise.
 *
 * The accent fills the cell inside its rule, and only the label takes the accent ink.
 * With the ink on the whole cell, the rule was ink at 20% on amber and the dark cell
 * before ran into the amber with no line between them.
 */
/** The band cell where an app shows its header nodes (`header` in view.json). */
export const BandSlotContext = createContext<Element | null>(null);

export function BandButton({
  className = '',
  isFirst = false,
  isPrimary = false,
  label,
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  /** This cell starts an open action run instead of continuing a ruled one. */
  isFirst?: boolean;
  /** This cell COMMITS something, and wears the accent while it has something to commit. */
  isPrimary?: boolean;
  /** The accessible name of an icon-only action. */
  label?: string;
}) {
  const isLive = isPrimary && !props.disabled;
  const isIconOnly = Boolean(label);
  return (
    <button
      type="button"
      className={`grid shrink-0 place-items-center self-stretch whitespace-nowrap font-mono text-meta font-bold focus-visible:outline-none disabled:cursor-not-allowed disabled:opacity-60 sm:text-ui mouse:text-meta ${
        isIconOnly
          ? `${iconControlClass} group w-12 bg-transparent px-0 text-current mouse:w-9`
          : `${isFirst ? '' : 'border-l border-current/20'} px-3 transition-colors duration-150 motion-reduce:transition-none sm:px-4 mouse:px-3 ${
              isLive
                ? 'bg-accent bg-clip-padding text-current focus-visible:bg-accent-2'
                : 'text-current focus-visible:bg-current/10'
            }`
      } ${className}`}
      aria-label={label}
      title={label}
      {...props}
    >
      <span
        className={
          isIconOnly
            ? 'pointer-events-none grid size-8 place-items-center transition-transform duration-150 group-active:scale-[0.94] group-disabled:scale-100 motion-reduce:transition-none mouse:size-7'
            : `translate-y-px ${isLive ? 'text-accent-foreground' : ''}`
        }
      >
        {children}
      </span>
    </button>
  );
}

/**
 * A single-line form field: one 32px touch / 28px pointer face in every location.
 * The wrapper extends touch reach to 44px without intercepting native caret placement.
 * Optional icon/action slots share this geometry; className only positions the field.
 * Chat composers and inline title editing keep their separate controls.
 */
const fieldClass = 'block w-full rounded-none border border-field-edge bg-input font-mono text-white transition-[border-color,box-shadow] duration-150 placeholder:text-dialog-hint focus:border-accent focus:outline-none focus:ring-1 focus:ring-accent/30 motion-reduce:transition-none';

export const Input = forwardRef<
  HTMLInputElement,
  InputHTMLAttributes<HTMLInputElement> & { icon?: ReactNode; action?: ReactNode; sizeMode?: 'compact' | 'form' }
>(function Input({ className = '', icon, action, sizeMode = 'compact', ...props }, ref) {
  // Keep password mask dots distinct without changing plain-text spacing.
  const masked = props.type === 'password' ? 'tracking-[0.15em]' : '';
  return (
    <span
      className={`relative block w-full min-w-0 self-center before:absolute before:inset-x-0 before:-top-1.5 before:h-1.5 before:content-[''] after:absolute after:inset-x-0 after:-bottom-1.5 after:h-1.5 after:content-[''] mouse:before:content-none mouse:after:content-none ${className}`}
      onPointerDown={(event) => {
        // Only the outer hit strips focus here; native text and action presses pass through.
        if (event.target === event.currentTarget) {
          event.preventDefault();
          event.currentTarget.querySelector('input')?.focus();
        }
      }}
    >
      <input
        ref={ref}
        className={`${fieldClass} py-0.5 ${sizeMode === 'form' ? 'h-11 text-base mouse:h-8 mouse:text-ui' : 'h-8 text-ui mouse:h-7'} ${icon ? 'pl-8 sm:pl-9' : 'pl-2.5 sm:pl-3'} ${action ? 'pr-10 mouse:pr-8 [&::-webkit-search-cancel-button]:hidden' : 'pr-2.5 sm:pr-3'} ${masked}`}
        {...props}
      />
      {icon && (
        <span
          aria-hidden="true"
          className="pointer-events-none absolute inset-y-0 left-2.5 flex items-center text-dialog-hint sm:left-3"
        >
          {icon}
        </span>
      )}
      {action && (
        <span className="absolute inset-y-0 right-0 flex items-center text-white">{action}</span>
      )}
    </span>
  );
});

/** Label one field with its visible name. */
export function Field({ label, children }: { label: ReactNode; children: ReactNode }) {
  return (
    <label className="flex min-w-0 flex-col items-start gap-1 font-mono text-meta font-medium text-dialog-hint">
      <span>{label}</span>
      {children}
    </label>
  );
}

export const TextArea = forwardRef<HTMLTextAreaElement, TextareaHTMLAttributes<HTMLTextAreaElement>>(
  function TextArea({ className = '', ...props }, ref) {
    return <textarea ref={ref} className={`${fieldClass} min-h-20 resize-y p-2.5 text-base mouse:text-ui ${className}`} {...props} />;
  },
);

/** Edit one saved value. Enter or blur saves; Escape discards the unsaved text. */
export function CommitInput({ value, onCommit, ...props }: Omit<InputHTMLAttributes<HTMLInputElement>, 'value' | 'onChange' | 'onBlur' | 'onKeyDown'> & {
  value: string;
  onCommit: (value: string) => void;
}) {
  const [pending, setPending] = useState<{ base: string; text: string }>();
  const draft = pending?.base === value ? pending.text : value;
  const commit = (input: HTMLInputElement) => {
    const next = input.value.trim();
    const valid = input.validity.valid && (!props.required || next !== '');
    setPending(undefined);
    if (valid && next !== value) onCommit(next);
  };
  return <Input {...props} sizeMode="form" value={draft}
    onChange={(event) => setPending({ base: value, text: event.currentTarget.value })}
    onBlur={(event) => commit(event.currentTarget)}
    onKeyDown={(event) => {
      if (event.nativeEvent.isComposing) return;
      if (event.key === 'Enter') {
        event.preventDefault();
        event.currentTarget.blur();
      } else if (event.key === 'Escape' && draft !== value) {
        event.preventDefault();
        setPending(undefined);
      }
    }}
  />;
}

/**
 * Hide every other branch from assistive tools while a panel is open; restore only
 * attributes we own. This is `aria-hidden`, not `inert`: `inert` restyles the whole
 * page behind on open and again on close, and the scrim already takes every press.
 */
function isolateLayer(node: HTMLDivElement | null) {
  if (!node?.isConnected) return;
  const changed: Element[] = [];
  for (let branch: Element = node; branch.parentElement; branch = branch.parentElement) {
    for (const sibling of branch.parentElement.children) {
      if (
        sibling !== branch &&
        !sibling.hasAttribute('aria-hidden') &&
        !sibling.matches('[aria-live]') &&
        !sibling.querySelector('[aria-live]')
      ) {
        sibling.setAttribute('aria-hidden', 'true');
        changed.push(sibling);
      }
    }
    if (branch.parentElement === node.ownerDocument.body) break;
  }
  return () => changed.forEach((element) => element.removeAttribute('aria-hidden'));
}

/** The tallest an open list grows, in CSS pixels, before it scrolls inside itself. */
const SELECT_LIST_HEIGHT = 320;

/** The part of its frame that an open panel can fill: the `70vh` that `menuPosition` places. */
const PANEL_SHARE = 0.7;

/** One row of an open list. A `null` value is the filter's none row, which clears every choice. */
type SelectRow = { key: string; value: string | null; label: string; disabled: boolean; isChosen: boolean };

/** Focus `option` and show it inside the scrolling `list`. Move no other scroller. */
function showOption(list: HTMLElement, option: HTMLElement) {
  option.focus({ preventScroll: true });
  if (option.offsetTop < list.scrollTop) list.scrollTop = option.offsetTop;
  else if (option.offsetTop + option.offsetHeight > list.scrollTop + list.clientHeight) {
    list.scrollTop = option.offsetTop + option.offsetHeight - list.clientHeight;
  }
}

/** The row that takes the focus when a list opens: the first chosen row, else the first available row. */
function openingOption(list: HTMLElement) {
  return (
    list.querySelector<HTMLElement>('[role="option"][aria-selected="true"]:not([aria-disabled])') ??
    list.querySelector<HTMLElement>('[role="option"]:not([aria-disabled])')
  );
}

/** What a panel that opens beside its trigger needs from its owner. */
type AnchoredLayer = {
  isOpen: boolean;
  /** The full-frame scrim that holds the panel. It mounts on `document.body`. */
  layerRef: RefObject<HTMLDivElement | null>;
  panelRef: RefObject<HTMLElement | null>;
  triggerRef: RefObject<HTMLElement | null>;
  /** The tallest the panel grows before it scrolls inside itself, in CSS pixels. */
  maxHeight: number;
  /** Make the panel at least as wide as its trigger. */
  isTriggerWide: boolean;
  /** Move the focus into the panel. This runs after the first placement, before the paint. */
  onOpen: (panel: HTMLElement) => void;
  /** A press outside the layer and the trigger closed the panel. Close it in the owner's state. */
  onOutsidePress: () => void;
  /** The panel closed for any reason. The page already shows to assistive tools again. */
  onClose: (trigger: HTMLElement) => void;
};

/**
 * Keep an open panel beside its trigger. The panel follows the scroll, the resize and
 * the phone keyboard, hides the page from assistive tools and closes on a press outside.
 * `Select` and the calendar field share it, so both open in the same frame and place.
 */
export function useAnchoredLayer(options: AnchoredLayer) {
  // The owner makes new callbacks on each render. The open panel reads the latest ones.
  const latest = useRef(options);
  useLayoutEffect(() => {
    latest.current = options;
  });
  const { isOpen } = options;

  useLayoutEffect(() => {
    const { layerRef, panelRef, triggerRef } = latest.current;
    const layer = layerRef.current;
    const panel = panelRef.current;
    const trigger = triggerRef.current;
    if (!isOpen || !layer || !panel || !trigger) return;
    // Measure once before the first paint, so the panel shows beside its trigger at once.
    const place = () => {
      const box = layer.getBoundingClientRect();
      // The keyboard can cover the foot of the layer. Place the panel in the part that shows.
      const visible = window.visualViewport;
      const top = visible ? Math.max(box.top, visible.offsetTop) : box.top;
      const bottom = visible && visible.height > 0 ? Math.min(box.bottom, visible.offsetTop + visible.height) : box.bottom;
      const frame = { left: box.left, top, width: box.width, height: Math.max(bottom - top, 0) };
      const anchor = trigger.getBoundingClientRect();
      const { maxHeight, isTriggerWide } = latest.current;
      const cap = frame.height > 0 ? Math.min(maxHeight, Math.floor(frame.height * PANEL_SHARE)) : maxHeight;
      if (isTriggerWide) {
        const room = frame.width > 0 ? frame.width - 2 * EDGE_MARGIN : anchor.width;
        panel.style.minWidth = `${Math.min(anchor.width, room)}px`;
      }
      panel.style.maxHeight = `${cap}px`;
      const width = panel.offsetWidth;
      // `menuPosition` aligns right edges. This right edge starts the panel where its trigger starts.
      const at = menuPosition(
        { top: anchor.top - frame.top, bottom: anchor.bottom - frame.top, right: anchor.left - frame.left + width },
        width,
        { width: frame.width, height: frame.height },
        panel.offsetHeight,
      );
      if (!at) return;
      panel.style.left = `${at.left}px`;
      panel.style.top = at.top === undefined ? '' : `${at.top + frame.top - box.top}px`;
      panel.style.bottom = at.bottom === undefined ? '' : `${at.bottom + box.bottom - bottom}px`;
      if (at.maxHeight !== undefined) panel.style.maxHeight = `${Math.min(cap, at.maxHeight)}px`;
    };
    place();
    latest.current.onOpen(panel);
    // Hide the page only after the focus left it: a hidden branch must not hold the focus.
    const restore = isolateLayer(layer);
    const onScroll = (event: Event) => {
      if (!(event.target instanceof Node && layer.contains(event.target))) place();
    };
    // The scrim takes a real press. This listener catches a press on a layer above the scrim.
    const onOutsidePress = (event: Event) => {
      const target = event.target;
      if (!(target instanceof Node) || layer.contains(target) || trigger.contains(target)) return;
      latest.current.onOutsidePress();
      // Give the focus back after the press, unless the press gave it to another control.
      window.setTimeout(() => {
        const active = document.activeElement;
        if (!active || active === document.body) trigger.focus({ preventScroll: true });
      }, 0);
    };
    const viewport = window.visualViewport;
    window.addEventListener('resize', place);
    viewport?.addEventListener('resize', place);
    viewport?.addEventListener('scroll', place);
    document.addEventListener('scroll', onScroll, true);
    document.addEventListener('pointerdown', onOutsidePress, true);
    return () => {
      window.removeEventListener('resize', place);
      viewport?.removeEventListener('resize', place);
      viewport?.removeEventListener('scroll', place);
      document.removeEventListener('scroll', onScroll, true);
      document.removeEventListener('pointerdown', onOutsidePress, true);
      restore?.();
      latest.current.onClose(trigger);
    };
  }, [isOpen]);
}

export type DropdownItem = {
  id: string;
  label: string;
  icon?: ReactNode;
  disabled?: boolean;
  checked?: boolean;
  danger?: boolean;
  shortcut?: string;
  children?: readonly DropdownItem[];
  isSeparator?: boolean;
};

type DropdownLevel = { item: DropdownItem; trigger: HTMLButtonElement };
const DROPDOWN_PANEL = 'w-[min(14rem,calc(100vw-1.5rem))] overflow-y-auto overscroll-contain rounded-none border border-dialog-edge bg-panel p-1 font-mono text-ui text-white shadow-float';

function DropdownPanel({ id, label, items, branch, onSubmenu, onChoose, onBack, onDismiss, panelRef, style }: {
  id?: string;
  label: string;
  items: readonly DropdownItem[];
  branch?: string;
  onSubmenu: (item: DropdownItem, trigger: HTMLButtonElement) => void;
  onChoose: (id: string) => void;
  onBack?: () => void;
  onDismiss: () => void;
  panelRef: RefObject<HTMLDivElement | null>;
  style?: CSSProperties;
}) {
  return (
    <div
      ref={panelRef}
      id={id}
      role="menu"
      tabIndex={-1}
      aria-label={label}
      className={`${style ? 'fixed' : 'absolute'} ${DROPDOWN_PANEL}`}
      style={style}
      onKeyDown={(event) => {
        if (event.key === 'Escape' || event.key === 'Tab' || (event.key === 'ArrowLeft' && onBack)) {
          event.preventDefault();
          event.stopPropagation();
          if (event.key !== 'Tab' && onBack) onBack();
          else onDismiss();
          return;
        }
        const step = event.key === 'ArrowDown' ? 1 : event.key === 'ArrowUp' ? -1 : 0;
        const rows = [...event.currentTarget.querySelectorAll<HTMLButtonElement>('button:not(:disabled)')];
        if (rows.length === 0) return;
        const at = rows.indexOf(document.activeElement as HTMLButtonElement);
        const next = step ? (at < 0 ? step > 0 ? 0 : rows.length - 1 : (at + step + rows.length) % rows.length) : event.key === 'Home' ? 0 : event.key === 'End' ? rows.length - 1 : -1;
        if (next < 0) return;
        event.preventDefault();
        event.stopPropagation();
        showOption(event.currentTarget, rows[next]);
      }}
    >
      {onBack && (
        <button type="button" role="menuitem" tabIndex={-1} className="flex min-h-10 w-full items-center gap-2 rounded-none px-2 text-left text-dialog-hint outline-none hover:bg-hover focus-visible:bg-hover mouse:min-h-7" onClick={onBack}>
          <ChevronIcon className="size-3 rotate-180" /> Back
        </button>
      )}
      {items.map((item) => item.isSeparator ? (
        <div key={item.id} role="separator" className="my-1 border-t border-edge-strong" />
      ) : (
        <button
          key={item.id}
          type="button"
          role={item.checked === undefined ? 'menuitem' : 'menuitemradio'}
          tabIndex={-1}
          data-node-id={item.id}
          disabled={item.disabled}
          aria-checked={item.checked}
          aria-haspopup={item.children ? 'menu' : undefined}
          aria-expanded={item.children ? branch === item.id : undefined}
          aria-keyshortcuts={item.shortcut}
          className={`flex min-h-10 w-full items-center gap-2 rounded-none px-2 py-1.5 text-left outline-none enabled:hover:bg-hover focus-visible:bg-hover disabled:opacity-50 mouse:min-h-7 ${item.danger ? 'text-err-ink' : 'text-white'}`}
          onClick={(event) => item.children ? onSubmenu(item, event.currentTarget) : onChoose(item.id)}
          onKeyDown={(event) => {
            if (event.key !== 'ArrowRight' || !item.children) return;
            event.preventDefault();
            event.stopPropagation();
            onSubmenu(item, event.currentTarget);
          }}
        >
          {item.checked !== undefined && <span aria-hidden="true" className="size-3 shrink-0">{item.checked && <CheckIcon className="size-3" />}</span>}
          {item.icon}
          <span className="min-w-0 flex-1 break-words">{item.label}</span>
          {item.children && <ChevronIcon className="size-3 shrink-0" />}
        </button>
      ))}
    </div>
  );
}

function DropdownSub({ level, ...props }: Omit<Parameters<typeof DropdownPanel>[0], 'panelRef' | 'style' | 'label' | 'items'> & {
  level: DropdownLevel;
}) {
  const panel = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const node = panel.current;
    if (!node) return;
    const place = () => {
      const box = level.trigger.getBoundingClientRect();
      const { innerWidth, innerHeight } = window;
      const margin = EDGE_MARGIN;
      const width = node.offsetWidth;
      const roomRight = innerWidth - margin - box.right;
      const roomLeft = box.left - margin;
      const beside = roomRight >= width + 4 || roomLeft >= width + 4;
      const left = beside ? roomRight >= width + 4 ? box.right + 4 : box.left - width - 4 : box.left;
      node.style.left = `${Math.max(margin, Math.min(left, innerWidth - width - margin))}px`;
      node.style.maxHeight = `${Math.max(0, innerHeight - 2 * margin)}px`;
      node.style.top = `${Math.max(margin, Math.min(box.top, innerHeight - node.offsetHeight - margin))}px`;
    };
    place();
    (node.querySelector<HTMLButtonElement>('[data-node-id]:not(:disabled)') ?? node).focus({ preventScroll: true });
    window.addEventListener('resize', place);
    return () => window.removeEventListener('resize', place);
  }, [level.trigger]);
  return <DropdownPanel {...props} label={level.item.label} items={level.item.children ?? []} panelRef={panel} style={{}} />;
}

/** A shared command menu with nested levels and keyboard focus. */
export function DropdownMenu({ label, icon, items, disabled, onChoose, nodeId }: {
  label: string;
  icon?: ReactNode;
  items: readonly DropdownItem[];
  disabled?: boolean;
  onChoose: (id: string) => void;
  nodeId?: string;
}) {
  const menuId = useId();
  const [open, setOpen] = useState(false);
  const [levels, setLevels] = useState<DropdownLevel[]>([]);
  const trigger = useRef<HTMLButtonElement>(null);
  const layer = useRef<HTMLDivElement>(null);
  const panel = useRef<HTMLDivElement>(null);
  const restoreFocus = useRef(false);
  const isOpen = open && !disabled;
  const dismiss = (restore = true) => {
    restoreFocus.current = restore;
    setOpen(false);
    setLevels([]);
  };
  const goBack = (index: number, anchor: HTMLButtonElement) => {
    setLevels((held) => held.slice(0, index));
    anchor.focus({ preventScroll: true });
  };
  useBackLayer(isOpen ? () => {
    const last = levels.at(-1);
    if (last) goBack(levels.length - 1, last.trigger);
    else dismiss();
  } : null);
  useAnchoredLayer({
    isOpen,
    layerRef: layer,
    panelRef: panel,
    triggerRef: trigger,
    maxHeight: 320,
    isTriggerWide: false,
    onOpen: (menu) => (menu.querySelector<HTMLButtonElement>('button:not(:disabled)') ?? menu).focus({ preventScroll: true }),
    onOutsidePress: () => dismiss(false),
    onClose: (button) => { if (restoreFocus.current) button.focus({ preventScroll: true }); },
  });
  const openSubmenu = (at: number, item: DropdownItem, anchor: HTMLButtonElement) => {
    setLevels((held) => [...held.slice(0, at), { item, trigger: anchor }]);
  };
  const choose = (id: string) => {
    dismiss();
    onChoose(id);
  };
  const activeLevels: DropdownLevel[] = [];
  let children = items;
  for (const level of levels) {
    const item = children.find((candidate) => candidate.id === level.item.id);
    if (!item?.children) break;
    activeLevels.push({ item, trigger: level.trigger });
    children = item.children;
  }
  return (
    <>
      <Button
        ref={trigger}
        data-node-id={nodeId}
        variant="secondary"
        pressEffect="none"
        className="inline-flex min-w-0 max-w-full items-center gap-2 align-middle"
        aria-haspopup="menu"
        aria-controls={isOpen ? menuId : undefined}
        aria-expanded={isOpen}
        aria-label={icon ? label : undefined}
        title={icon ? label : undefined}
        disabled={disabled}
        onClick={() => isOpen ? dismiss() : setOpen(true)}
        onKeyDown={(event) => {
          if (event.key !== 'ArrowDown' && event.key !== 'ArrowUp') return;
          event.preventDefault();
          event.stopPropagation();
          setOpen(true);
        }}
      >
        {icon ?? <><span className="truncate">{label}</span><ChevronIcon open className="size-3 shrink-0 opacity-70" /></>}
      </Button>
      {isOpen && createPortal(
        <div
          ref={layer}
          role="presentation"
          className="fixed inset-0 z-[60]"
          onClick={(event) => { if (event.target === event.currentTarget) dismiss(); }}
        >
          <DropdownPanel id={menuId} panelRef={panel} label={label} items={items} branch={activeLevels[0]?.item.id} onChoose={choose} onDismiss={dismiss} onSubmenu={(item, anchor) => openSubmenu(0, item, anchor)} />
          {activeLevels.map((level, i) => (
            <DropdownSub key={level.item.id} level={level} branch={activeLevels[i + 1]?.item.id} onChoose={choose} onDismiss={dismiss} onBack={() => goBack(i, level.trigger)} onSubmenu={(item, anchor) => openSubmenu(i + 1, item, anchor)} />
          ))}
        </div>, document.body,
      )}
    </>
  );
}

/**
 * A choice with app-owned faces and a listbox anchored to its trigger.
 *
 * The list opens in the frame of the press. It does not lock the scroll, the body
 * pointer events or the focus of the page behind it: the old primitive did all three,
 * each one restyled the whole page, and on a phone the list came seconds after the
 * tap. A scrim over the app takes the press that closes the list, so that press never
 * reaches the page, and `aria-hidden` keeps assistive tools inside the open list. The
 * layer mounts on `document.body`: a child added to the app shell lays out the whole app.
 *
 * Arrows explore; Enter/Space commits; Escape and Tab cancel without dismissing a
 * parent; the phone's back closes the list first. Callers own the saved value;
 * rejected saves never replace it optimistically here.
 *
 * Given `values` instead of `value`, it is a filter that holds any number of choices:
 * Enter, Space or a tap toggles one and the list stays open for the next, and the
 * `noneLabel` row at the top clears them all and closes it.
 */
export const Select = forwardRef<
  HTMLButtonElement,
  Pick<
    ButtonHTMLAttributes<HTMLButtonElement>,
    'id' | 'aria-label' | 'aria-labelledby' | 'aria-describedby' | 'aria-busy' | 'disabled' | 'className'
  > & {
    options: readonly { value: string; label: string; disabled?: boolean }[];
  } & (
      | {
          value: string;
          onValueChange: (value: string) => void;
          /** What the trigger says while the value names no option. */
          placeholder?: string;
          values?: never;
          onValuesChange?: never;
          noneLabel?: never;
        }
      | {
          values: readonly string[];
          onValuesChange: (values: string[]) => void;
          /** What the trigger says while nothing is chosen, and the row that clears the choices. */
          noneLabel: string;
          value?: never;
          onValueChange?: never;
          placeholder?: never;
        }
    )
>(function Select(
  {
    value,
    onValueChange,
    values,
    onValuesChange,
    noneLabel = '',
    placeholder = '',
    options,
    disabled = false,
    className = '',
    ...props
  },
  ref,
) {
  const [open, setOpen] = useState(false);
  const triggerRef = useRef<HTMLButtonElement>(null);
  const layerRef = useRef<HTMLDivElement>(null);
  const listRef = useRef<HTMLDivElement>(null);
  // The gesture in progress. None of it is rendered.
  const gestureRef = useRef({
    // iOS can send a click after a press closed the list. Ignore that same gesture.
    dismissedPress: false,
    // A mouse opens the list on press. The click that ends that press must not close it.
    pressOpened: false,
    // Only a close that the reader asked for gives the focus back to the trigger.
    returnFocus: false,
    typed: '',
    typedTimer: 0,
  });
  useImperativeHandle(ref, () => triggerRef.current as HTMLButtonElement, []);
  const generatedId = useId();
  const triggerId = props.id ?? generatedId;
  const listboxId = `${generatedId}-listbox`;
  const unavailable = disabled || options.length === 0;
  const isChosen = (option: string) => (values ? values.includes(option) : option === value);
  const chosen = options.filter((option) => isChosen(option.value));
  const label = !values
    ? options.length === 0
      ? 'No options available'
      : (chosen[0]?.label ?? (value || placeholder))
    : values.length === 0
      ? noneLabel
      : chosen.length > 0
        ? chosen.map((option) => option.label).join(', ')
        : `${values.length} selected`;
  const rows: SelectRow[] = [
    ...(values ? [{ key: 'none', value: null, label: noneLabel, disabled: false, isChosen: values.length === 0 }] : []),
    ...options.map((option) => ({
      key: `option:${option.value}`,
      value: option.value,
      label: option.label,
      disabled: option.disabled ?? false,
      isChosen: isChosen(option.value),
    })),
  ];
  if (unavailable && open) setOpen(false);
  const isOpen = open && !unavailable;

  const dismiss = () => {
    gestureRef.current.returnFocus = true;
    setOpen(false);
  };
  // The phone's back closes the open list before the screen under it.
  useBackLayer(isOpen ? dismiss : null);

  useAnchoredLayer({
    isOpen,
    layerRef,
    panelRef: listRef,
    triggerRef,
    maxHeight: SELECT_LIST_HEIGHT,
    isTriggerWide: true,
    onOpen: (list) => {
      const start = openingOption(list);
      if (start) showOption(list, start);
      else list.focus({ preventScroll: true });
    },
    onOutsidePress: () => {
      gestureRef.current.dismissedPress = true;
      setOpen(false);
    },
    onClose: (trigger) => {
      const gesture = gestureRef.current;
      window.clearTimeout(gesture.typedTimer);
      gesture.typed = '';
      if (gesture.returnFocus) {
        gesture.returnFocus = false;
        trigger.focus({ preventScroll: true });
      }
    },
  });

  const commit = (row: SelectRow, element: HTMLElement) => {
    if (row.disabled) return;
    if (values && row.value !== null) {
      const option = row.value;
      onValuesChange?.(values.includes(option) ? values.filter((entry) => entry !== option) : [...values, option]);
      element.focus({ preventScroll: true });
      return;
    }
    if (values) onValuesChange?.([]);
    else if (row.value !== null && row.value !== value) onValueChange?.(row.value);
    dismiss();
  };

  const onListKeyDown = (event: KeyboardEvent<HTMLDivElement>) => {
    // Do not let the surrounding dialog interpret a picker key as its own.
    event.stopPropagation();
    const list = event.currentTarget;
    const items = [...list.querySelectorAll<HTMLElement>('[role="option"]:not([aria-disabled])')];
    const at = items.indexOf(event.target as HTMLElement);
    const gesture = gestureRef.current;
    const steps: Record<string, number> = {
      ArrowDown: at + 1,
      ArrowUp: at < 0 ? items.length - 1 : at - 1,
      Home: 0,
      PageUp: 0,
      End: items.length - 1,
      PageDown: items.length - 1,
    };
    const step = steps[event.key];
    if (event.key === 'Escape' || event.key === 'Tab') {
      event.preventDefault();
      dismiss();
    } else if (step !== undefined) {
      event.preventDefault();
      const item = items[Math.min(Math.max(step, 0), items.length - 1)];
      if (item) showOption(list, item);
    } else if (event.key === 'Enter' || (event.key === ' ' && gesture.typed === '')) {
      event.preventDefault();
      const item = items[at];
      const row = item ? rows[Number(item.dataset.index)] : undefined;
      if (item && row) commit(row, item);
    } else if (event.key.length === 1 && !event.ctrlKey && !event.metaKey && !event.altKey) {
      // Typeahead: the typed letters move to the next row that starts with them.
      event.preventDefault();
      window.clearTimeout(gesture.typedTimer);
      gesture.typed += event.key.toLowerCase();
      gesture.typedTimer = window.setTimeout(() => {
        gesture.typed = '';
      }, 1000);
      const typed = gesture.typed;
      const repeated = [...typed].every((char) => char === typed[0]);
      const needle = repeated ? typed.slice(0, 1) : typed;
      const from = repeated ? at + 1 : Math.max(at, 0);
      const match = [...items.slice(from), ...items.slice(0, from)].find((item) =>
        (rows[Number(item.dataset.index)]?.label ?? '').toLowerCase().startsWith(needle),
      );
      if (match) showOption(list, match);
    }
  };

  return (
    <>
      <button
        {...props}
        ref={triggerRef}
        type="button"
        role="combobox"
        id={triggerId}
        title={label}
        disabled={unavailable}
        aria-autocomplete="none"
        aria-expanded={isOpen}
        aria-controls={isOpen ? listboxId : undefined}
        data-state={isOpen ? 'open' : 'closed'}
        onPointerDown={(event) => {
          const gesture = gestureRef.current;
          if (unavailable || event.button !== 0 || event.ctrlKey) return;
          if (isOpen) {
            // A press on the trigger of an open list closes it. Its click must not open the list again.
            gesture.dismissedPress = true;
            dismiss();
            return;
          }
          gesture.dismissedPress = false;
          gesture.pressOpened = event.pointerType === 'mouse';
          if (gesture.pressOpened) {
            // A mouse opens on press, like a native select. Keep the focus that the list takes.
            event.preventDefault();
            setOpen(true);
          }
        }}
        onClick={(event) => {
          const gesture = gestureRef.current;
          // A click with `detail` 0 comes from a keyboard or an assistive tool, never from the press above.
          const isPressEnd = event.detail > 0 && (gesture.dismissedPress || gesture.pressOpened);
          gesture.dismissedPress = false;
          gesture.pressOpened = false;
          if (isPressEnd) return;
          if (isOpen) dismiss();
          else setOpen(true);
        }}
        onKeyDown={(event) => {
          if (isOpen) {
            // The open list owns the keys, also before the focus reaches it.
            event.stopPropagation();
            if (event.key === 'Escape') {
              event.preventDefault();
              dismiss();
            }
            return;
          }
          if (!['ArrowDown', 'ArrowUp', 'Enter', ' '].includes(event.key)) return;
          event.preventDefault();
          setOpen(true);
        }}
        className={`relative inline-flex h-8 min-w-11 max-w-full items-center justify-between gap-2 self-center rounded-none border border-field-edge bg-input px-2.5 font-mono text-ui text-white after:absolute after:inset-x-0 after:-inset-y-1.5 sm:px-3 after:content-[''] enabled:hover:text-accent-ink focus-visible:border-accent focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed disabled:text-muted data-[state=open]:border-accent mouse:h-7 mouse:after:content-none ${className}`}
      >
        <span className="min-w-0 truncate text-left">{label}</span>
        <ChevronIcon open className={`size-3 shrink-0 ${isOpen ? 'rotate-180' : ''}`} />
      </button>
      {isOpen &&
        createPortal(
          <div
            ref={layerRef}
            role="presentation"
            className="fixed inset-0 z-[60] touch-none"
            onClick={(event) => {
              if (event.target === event.currentTarget) dismiss();
            }}
          >
            <div
              ref={listRef}
              id={listboxId}
              role="listbox"
              tabIndex={-1}
              aria-label={props['aria-label']}
              aria-labelledby={props['aria-labelledby'] ?? (props['aria-label'] ? undefined : triggerId)}
              aria-multiselectable={values ? true : undefined}
              className="absolute max-w-[min(24rem,calc(100vw-1.5rem))] overflow-y-auto overscroll-contain rounded-none border border-dialog-edge bg-panel font-mono text-ui text-white shadow-float"
              onKeyDown={onListKeyDown}
            >
              {rows.map((row, index) => (
                <div
                  key={row.key}
                  role="option"
                  data-index={index}
                  tabIndex={row.disabled ? undefined : -1}
                  aria-selected={row.isChosen}
                  aria-disabled={row.disabled || undefined}
                  data-disabled={row.disabled ? '' : undefined}
                  onClick={(event) => commit(row, event.currentTarget)}
                  className="flex min-h-11 select-none items-center gap-2 border-b border-edge px-2.5 py-1.5 outline-none last:border-b-0 aria-selected:bg-panel-2 data-[disabled]:pointer-events-none data-[disabled]:text-muted [&:not([data-disabled])]:hover:text-accent-ink focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent mouse:min-h-7"
                >
                  <span className="min-w-0 flex-1 break-words">{row.label}</span>
                  <span aria-hidden="true" className="ml-auto flex size-3 shrink-0 items-center justify-center">
                    {row.isChosen && <CheckIcon className="size-3" />}
                  </span>
                </div>
              ))}
            </div>
          </div>,
          document.body,
        )}
    </>
  );
});

/** How long a mouse rests on a trigger before its note shows. A desktop tooltip waits this long too. */
const HOVER_NOTE_DELAY = 500;

/** A note that closed this recently makes the next one show at once, like desktop tooltips. */
const HOVER_NOTE_WARM = 400;

/** When the last note closed. One mouse shows one note at a time, so the page shares it. */
let hoverNoteClosedAt = -Infinity;

/** The controls that a note spans when its label sits inside one, and rows marked `data-hover-note-frame`. */
const HOVER_NOTE_FRAME = 'button, a[href], [role="button"], [data-hover-note-frame]';

/** The area that holds a note, such as a session. Without one, the note uses the window. */
const HOVER_NOTE_BOUNDS = '[data-hover-note-bounds]';

/** The room for a note: its area below the own header of that area, else the window. */
function hoverNoteArea(trigger: HTMLElement): DOMRect {
  const bounds = trigger.closest(HOVER_NOTE_BOUNDS);
  if (!bounds) return new DOMRect(0, 0, window.innerWidth, window.innerHeight);
  const area = bounds.getBoundingClientRect();
  const head = bounds.querySelector(':scope > header')?.getBoundingClientRect();
  const top = head ? Math.max(area.top, head.bottom) : area.top;
  return new DOMRect(area.left, top, area.width, Math.max(area.bottom - top, 0));
}

/**
 * THE LONG TEXT BEHIND A SHORT LABEL, shown when a mouse rests on the label.
 *
 * Use it instead of `title`. The system paints a `title` as its own grey box in a system
 * font, at any size: a long subagent task covered most of the window. This note uses the
 * floating surface of the app. Inside a control, such as a table row, the note spans that
 * control, or a row marked `data-hover-note-frame`, and shows its whole text under or over it, as tall as its area allows: the
 * nearest `data-hover-note-bounds` below its own `header`, such as a session, else the
 * window. Outside a control, the note starts at the label. A note that its area cannot hold fades at its foot. A text note keeps its own line breaks. Only a mouse opens it: a finger has no hover, and its press opens the row.
 * A press, a scroll, Escape or leaving the window closes it. It never takes the pointer
 * or the focus, so the control under it works as before.
 *
 * `className` places the trigger, for example a grid cell. Its child carries the paint.
 *
 * Cut a long label with `line-clamp-1`, not `truncate`. WebKit shows its own grey tooltip over
 * text that `text-overflow: ellipsis` cuts, so a note opened over it showed two boxes.
 */
export function HoverNote({ note, children, className = '' }: { note: ReactNode; children: ReactNode; className?: string }) {
  const [isOpen, setOpen] = useState(false);
  const triggerRef = useRef<HTMLSpanElement>(null);
  const panelRef = useRef<HTMLDivElement>(null);
  const bodyRef = useRef<HTMLDivElement>(null);
  const timerRef = useRef(0);
  const id = useId();

  useEffect(() => () => window.clearTimeout(timerRef.current), []);

  useLayoutEffect(() => {
    const trigger = triggerRef.current;
    const panel = panelRef.current;
    const body = bodyRef.current;
    if (!isOpen || !trigger || !panel || !body) return;
    // Place the note before its first paint. A note in a control takes the full width of
    // that control first, so its measured height decides the side.
    const control = trigger.closest<HTMLElement>(HOVER_NOTE_FRAME);
    let at;
    if (control) {
      const box = control.getBoundingClientRect();
      const area = hoverNoteArea(trigger);
      panel.style.maxWidth = 'none';
      panel.style.maxHeight = 'none';
      panel.style.width = `${Math.min(box.width, area.width - 2 * EDGE_MARGIN)}px`;
      // Place the note in the coordinates of its area, then move it back to the window.
      const local = spanningPosition(
        { top: box.top - area.top, bottom: box.bottom - area.top },
        { left: box.left - area.left, width: box.width },
        { width: area.width, height: area.height },
        panel.offsetHeight,
      );
      at = {
        ...local,
        left: local.left + area.left,
        top: local.top === undefined ? undefined : local.top + area.top,
        bottom: local.bottom === undefined ? undefined : local.bottom + window.innerHeight - area.bottom,
      };
    } else {
      // `menuPosition` aligns right edges. This right edge starts the note where its label starts.
      const anchor = trigger.getBoundingClientRect();
      const width = panel.offsetWidth;
      at = menuPosition({ top: anchor.top, bottom: anchor.bottom, right: anchor.left + width }, width, undefined, panel.offsetHeight);
    }
    if (at) {
      panel.style.left = `${at.left}px`;
      panel.style.top = at.top === undefined ? 'auto' : `${at.top}px`;
      panel.style.bottom = at.bottom === undefined ? 'auto' : `${at.bottom}px`;
      if (at.maxHeight !== undefined) panel.style.maxHeight = `${at.maxHeight}px`;
    }
    body.dataset.cut = String(body.scrollHeight > body.clientHeight);
    const shut = () => setOpen(false);
    const onKey = (event: globalThis.KeyboardEvent) => {
      if (event.key === 'Escape') shut();
    };
    document.addEventListener('pointerdown', shut, true);
    document.addEventListener('scroll', shut, true);
    document.addEventListener('keydown', onKey, true);
    window.addEventListener('blur', shut);
    return () => {
      document.removeEventListener('pointerdown', shut, true);
      document.removeEventListener('scroll', shut, true);
      document.removeEventListener('keydown', onKey, true);
      window.removeEventListener('blur', shut);
      hoverNoteClosedAt = performance.now();
    };
  }, [isOpen]);

  return (
    <span
      ref={triggerRef}
      className={className}
      aria-describedby={isOpen ? id : undefined}
      onPointerEnter={(event) => {
        if (note === null || note === undefined || note === '' || event.pointerType !== 'mouse' || event.buttons !== 0) return;
        window.clearTimeout(timerRef.current);
        const isWarm = performance.now() - hoverNoteClosedAt < HOVER_NOTE_WARM;
        timerRef.current = window.setTimeout(() => setOpen(true), isWarm ? 0 : HOVER_NOTE_DELAY);
      }}
      onPointerLeave={() => {
        window.clearTimeout(timerRef.current);
        setOpen(false);
      }}
    >
      {children}
      {isOpen &&
        createPortal(
          <div
            ref={panelRef}
            id={id}
            role="tooltip"
            className="pointer-events-none fixed left-0 top-0 z-[70] flex max-h-[70vh] w-max max-w-[min(30rem,calc(100vw-1.5rem))] flex-col rounded-none border border-dialog-edge bg-panel px-3 py-2 text-left font-mono text-ui font-normal normal-case text-white no-underline shadow-float transition-opacity duration-150 starting:opacity-0 motion-reduce:transition-none"
          >
            <div
              ref={bodyRef}
              className={`min-h-0 overflow-hidden [overflow-wrap:anywhere] data-[cut=true]:[mask-image:linear-gradient(to_bottom,black_calc(100%_-_2rem),transparent)] ${typeof note === 'string' ? 'whitespace-pre-wrap' : ''}`}
            >
              {note}
            </div>
          </div>,
          document.body,
        )}
    </span>
  );
}

/**
 * A SHORT STATE MESSAGE, with one optional title band and one way out.
 *
 * Plain banners remain compact prose. A titled banner owns its two-line hierarchy and
 * padding here, while its dismiss control becomes the trailing band cell: no call site
 * can strand the close mark inside spare left/right padding or put the detail back beside
 * the title. `neutral` is for information that is neither success, warning nor failure.
 */
export function Banner({
  kind,
  title,
  dismiss,
  role = 'status',
  children,
}: {
  kind: 'neutral' | 'ok' | 'warn' | 'err';
  role?: 'status' | 'alert';
  title?: ReactNode;
  dismiss?: { label: string; onClick: () => void };
  children: ReactNode;
}) {
  const colors = {
    neutral: 'border-edge-strong bg-level-project text-footer-strong',
    ok: 'border-ok/50 bg-ok/10 text-footer-strong',
    warn: 'border-warn-strong/60 bg-warn-surface text-warn',
    err: 'border-err/50 bg-err/10 text-err',
  }[kind];
  const isTitled = title !== undefined;

  return (
    <div
      className={`border font-mono text-body [overflow-wrap:anywhere] ${colors} ${
        isTitled ? 'flex min-h-12 items-stretch p-0' : dismiss ? 'flex items-center gap-2 py-1 pr-1 pl-3' : 'px-3 py-2'
      }`}
      role={role}
    >
      {isTitled ? (
        <>
          <div className="min-w-0 flex-1 px-3 py-1">
            <div className="block text-title font-bold">{title}</div>
            <div className="block truncate text-body text-footer-strong">{children}</div>
          </div>
          {dismiss ? <CloseButton isBand label={dismiss.label} onClick={dismiss.onClick} /> : null}
        </>
      ) : dismiss ? (
        <>
          <div className="min-w-0 flex-1 py-1">{children}</div>
          <CloseButton label={dismiss.label} onClick={dismiss.onClick} />
        </>
      ) : (
        children
      )}
    </div>
  );
}

/**
 * ONE TOAST: a short notice that leaves by itself, in the top-left corner of a session.
 *
 * The border carries the level, so the text keeps the plain reading colour. The top row
 * holds the bold title with the extension that sent it, and the close mark in the
 * top-right corner. A grey rule runs under the title, not under the close mark. Long
 * text stops after four lines. When more notices wait, the page counter is in the
 * bottom-right corner. The bar on the bottom edge shrinks for the time that is left
 * over a faint track; it stands still while the notice waits behind another page. A
 * notice without a title or a source keeps the close mark on its first text line.
 */
export function Toast({
  kind,
  title,
  source,
  onDismiss,
  page,
  countdown,
  children,
}: {
  kind: 'neutral' | 'ok' | 'warn' | 'err';
  title?: string;
  source?: string;
  onDismiss: () => void;
  /** The place of this notice among the notices that wait, with the two page turns. */
  page?: { index: number; total: number; onPrevious: () => void; onNext: () => void };
  /** The time on screen: the whole duration and the part that is left. */
  countdown?: { durationMs: number; remainingMs: number };
  children: ReactNode;
}) {
  const tone = {
    neutral: { edge: 'border-link', fill: 'bg-link', track: 'bg-link/30' },
    ok: { edge: 'border-ok', fill: 'bg-ok', track: 'bg-ok/30' },
    warn: { edge: 'border-warn-strong', fill: 'bg-warn-strong', track: 'bg-warn-strong/30' },
    err: { edge: 'border-err', fill: 'bg-err', track: 'bg-err/30' },
  }[kind];
  const isPaged = page !== undefined && page.total > 1;
  const isHeaded = Boolean(title || source);
  const close = <CloseButton label="Dismiss" onClick={onDismiss} />;
  const turn = 'grid size-6 shrink-0 place-items-center text-muted hover:text-dialog-foreground';

  return (
    <div
      role="status"
      className={`pointer-events-auto relative border ${countdown ? 'border-b-0' : ''} ${tone.edge} bg-panel pt-1 pr-1 pb-2.5 pl-3 font-mono text-body text-dialog-foreground shadow-float [overflow-wrap:anywhere] transition-[opacity,translate] duration-200 starting:-translate-x-2 starting:opacity-0 motion-reduce:transition-none`}
    >
      {isHeaded ? (
        <>
          <div className="mb-1 flex items-center gap-1">
            <div className="min-w-0 flex-1 truncate border-b border-edge-strong">
              {title ? <span className="font-bold">{title}</span> : null}
              {title && source ? <span className="text-muted"> · </span> : null}
              {source ? <span className="text-muted">{source}</span> : null}
            </div>
            {close}
          </div>
          <div className="line-clamp-4 pr-2 whitespace-pre-wrap">{children}</div>
        </>
      ) : (
        <div className="flex items-start gap-1">
          <div className="line-clamp-4 min-w-0 flex-1 pt-1 whitespace-pre-wrap">{children}</div>
          {close}
        </div>
      )}
      {isPaged ? (
        <div className="flex items-center justify-end text-muted tabular-nums">
          <button type="button" aria-label="Previous notice" title="Previous notice" className={turn} onClick={page.onPrevious}>
            ‹
          </button>
          <span aria-label={`Notice ${page.index + 1} of ${page.total}`}>
            {page.index + 1}/{page.total}
          </span>
          <button type="button" aria-label="Next notice" title="Next notice" className={turn} onClick={page.onNext}>
            ›
          </button>
        </div>
      ) : null}
      {countdown ? (
        <div aria-hidden="true" className={`absolute -inset-x-px bottom-0 h-1 ${tone.track}`} />
      ) : null}
      {countdown ? (
        <div
          key={countdown.remainingMs}
          aria-hidden="true"
          className={`absolute -inset-x-px bottom-0 h-1 origin-left ${tone.fill} animate-toast-countdown`}
          style={
            {
              '--toast-left': String(Math.min(1, countdown.remainingMs / countdown.durationMs)),
              animationDuration: `${countdown.remainingMs}ms`,
            } as CSSProperties
          }
        />
      ) : null}
    </div>
  );
}

/**
 * ONE DESKTOP BOX for every dialog: the same height, whatever is inside it.
 *
 * A dialog that sizes itself to its content makes the scrim jump — "Manage projects"
 * stood two-thirds of the window tall while the question beside it was a strip. Above
 * `sm:` they are the same rectangle and the CONTENT scrolls inside it; below it a
 * `full` sheet is simply the whole phone.
 */
const DIALOG_DESKTOP_HEIGHT = 'sm:h-[min(38rem,100%)]';

/**
 * THE ONE MODAL: a FULL-SCREEN sheet on a phone, a fixed dialog over a scrim on a desktop.
 *
 * iOS taught the thumb that a surface which arrives from the bottom edge is the one
 * it can reach and flick away, so `Menu` already slid up from there while a dialog
 * with the very same job — "Manage projects" — dropped into the middle of the glass.
 * Two layers, two physics, one hand. The sheet wins below `sm:`: it takes the WHOLE
 * glass, owns both safe areas itself, and travels its own height on the way in.
 *
 * `Menu` is the other half of that contract — a sheet on a phone, a popover under
 * the control it came from. Between them they are every layer this app puts over
 * itself, so no screen writes the safe-area scrim out by hand again; two of them
 * had already drifted into two copies of the same forty characters.
 */
/**
 * WHETHER THE SHEET AROUND A `DialogFrame` STOPS AT ITS CONTENT — the one thing the
 * frame cannot see about itself. Such a sheet is welded to the BOTTOM edge and starts
 * partway down the glass, so there is no notch above it to clear: padding its top with
 * the safe-area inset hangs 47 dead pixels of panel paper over the title on every
 * iPhone. Default `false`, so a frame opened outside `Modal`, and the full-bleed sheet
 * that IS the whole phone, keep clearing the notch.
 */
const IsContentSheet = createContext(false);

/**
 * WHERE A LAYER THAT COVERS THE APP IS MOUNTED, AND HOW IT IS POSITIONED.
 *
 * The native iOS keyboard pins the app SHELL — not the layout viewport — to the
 * visible glass (`useVisualViewportShell`), and the same is true of a mobile web
 * browser, whose `dvh` never subtracts a keyboard. A layer portalled to
 * `document.body` therefore keeps the full glass height and leaves everything at
 * its bottom edge, focused fields included, underneath the keyboard.
 *
 * So every full-screen layer mounts INSIDE the shell and is `absolute` in it;
 * `fixed` on the body is only the fallback for a mount taken before the shell
 * exists. `Modal` and the opened document (`DocArtifact`) are both that layer,
 * which is why the rule is one function rather than two copies of a selector.
 */
export function overlayLayer(): {
  host: HTMLElement;
  position: 'absolute' | 'fixed';
} {
  const host = document.querySelector<HTMLElement>('[data-viewport-shell]') ?? document.body;
  return { host, position: host === document.body ? 'fixed' : 'absolute' };
}

/**
 * WHERE A LAYER THAT COVERS ONLY THE OPEN SESSION MOUNTS.
 *
 * A run is the session's own work, and the desk beside it is not part of the
 * question: on a wide window the app layer dimmed the session list and the
 * header along with the transcript, so one opened run took the whole screen.
 * The session screen marks its own positioned root (`data-session-surface`),
 * and a layer that belongs to that session stands `absolute` INSIDE it — scrim,
 * box and all — leaving everything outside the pane legible and clickable.
 *
 * That root is itself inside the shell, so such a layer keeps the keyboard
 * behaviour `overlayLayer` exists for. With no session on screen there is
 * nothing to stand in, and the app shell is the fallback.
 */
export function sessionLayer(): {
  host: HTMLElement;
  position: 'absolute' | 'fixed';
} {
  const host = document.querySelector<HTMLElement>('[data-session-surface]');
  return host ? { host, position: 'absolute' } : overlayLayer();
}

export function Modal({
  onDismiss,
  size = 'full',
  within = 'app',
  children,
}: {
  onDismiss: () => void;
  /**
   * `full` is the screen: a list, a browser, anything that wants every pixel.
   *
   * `fit` is a short task: a confirmation that should stop at its content. It
   * rises from the bottom edge on a phone.
   *
   * `wide` is for the application's two-column settings (this device and the
   * machines). Same scrim, same physics, same desktop width, but a fixed
   * desktop height. Below `sm:` the columns stack and stop at content.
   *
   * `split` is a search: the sessions found beside the messages that matched, or
   * a scoped settings catalog with its search field. It is the whole phone, like
   * `full`, so neither a late answer nor a query moves the box. From `sm:` up it
   * takes the width of `wide` at the fixed desktop height.
   */
  size?: 'full' | 'fit' | 'wide' | 'split';
  /**
   * WHAT THE DIALOG STANDS OVER. `app` is every dialog that belongs to the whole
   * application — settings, the machine fleet, a confirmation — and it covers the
   * shell.
   *
   * `session` is a dialog about ONE session, and it stands in that session's pane
   * instead. On a desk that is a list and a transcript side by side, an opened run,
   * a parked question and the pick of the model THIS session runs on have no business
   * dimming the list beside them. A `full` or `wide` one takes every pixel of that pane —
   * the pane is already the bound the desktop box exists to impose — while `fit`
   * stops at its content, centred in the pane it belongs to.
   */
  within?: 'app' | 'session';
  children: ReactNode;
}) {
  const { host: portalHost, position } = within === 'session' ? sessionLayer() : overlayLayer();
  const dismissOnClick = useRef(false);
  // BACK IS A STROKE IN HERE TOO. A dialog that took the glass is a place the reader
  // arrived at, and a finger drawn in from its left edge is how the phone in their hand
  // says "back" — so the box rides the finger and the lift dismisses it, exactly as the
  // same stroke leaves a session. This box IS the layer on top: it drags where it
  // stands, and what it uncovers is already behind it, so nothing waits under.
  const { pane: edgeBack } = useEdgeBack(onDismiss, { isLayer: true });
  // ONLY `full` AND `split` PAPER THE WHOLE PHONE. Reported over settings on an iPhone: with the
  // application fold closed and three machines listed, two thirds of the glass below the
  // last row was blank panel. A sheet that stops at its content rises from the bottom
  // edge instead, and its ceiling is the glass minus the notch it never stands under.
  const stopsAtContent = size !== 'full' && size !== 'split';
  // A DIALOG THAT BELONGS TO ONE SESSION TAKES THAT SESSION WHOLE. The desktop box keeps a
  // question from papering the window, but a session layer is already bounded by the pane it
  // stands in, so the same cap left an opened run as a small window in the middle of a pane it
  // could have had. Reported: opening a live run should fill the session it belongs to.
  const fillsPane = within === 'session' && !stopsAtContent;
  // A SHEET STANDS ON THE BOTTOM EDGE, keyboard or not. Reported on an iPhone: a sheet
  // with a one-time code floated above an empty band that waited for the keyboard, and
  // the band never matched the pad that rose. The keyboard pins the shell, and the sheet
  // rides that pin.
  const phoneCeiling = 'max-h-[calc(100%-env(safe-area-inset-top))]';
  const boxHeight = stopsAtContent
    ? `${phoneCeiling} ${size === 'fit' ? 'sm:h-auto' : DIALOG_DESKTOP_HEIGHT}`
    : fillsPane
      ? 'sm:h-full'
      : DIALOG_DESKTOP_HEIGHT;
  const desktopWidth = size === 'wide' || size === 'split'
    ? 'sm:max-w-4xl mouse:max-w-6xl'
    : 'sm:max-w-xl';
  const boxWidth = fillsPane ? 'sm:max-w-none' : desktopWidth;

  return createPortal(
    <div
      className={`${position} inset-0 z-50 flex justify-center transition-opacity duration-200 starting:opacity-0 motion-reduce:transition-none sm:items-center sm:pb-[max(1rem,env(safe-area-inset-bottom))] sm:pl-[max(1rem,env(safe-area-inset-left))] sm:pr-[max(1rem,env(safe-area-inset-right))] sm:pt-[max(1rem,env(safe-area-inset-top))] ${
        stopsAtContent ? 'items-end' : 'items-stretch'
      }`}
      role="presentation"
      onPointerDown={(event) => {
        dismissOnClick.current = event.target === event.currentTarget;
      }}
      onClick={(event) => {
        if (dismissOnClick.current && event.target === event.currentTarget) onDismiss();
        dismissOnClick.current = false;
      }}
    >
      {/* ONE SIZE. On the phone a full dialog IS the screen — full bleed, full height,
          so a list inside it gets every pixel the glass has and the verbs at its
          foot are always in the same place. From `sm:` up every dialog that asks one
          question is the same box (`sm:max-w-xl`, `DIALOG_DESKTOP_HEIGHT`): a question
          and a file browser that open over the same screen used to be two different
          rectangles.

          A `fit` dialog is one exception, and it is a SIZE rather than a second
          modal: same scrim, same physics, same box — it simply stops at its content.
          Its ceiling is the glass MINUS the notch: a sheet that stops at its content
          clears no notch itself (`IsContentSheet`), so one grown to its cap — fifteen
          provider presets — would otherwise stand its title under the clock.
          `wide` is the other, and it is a LAYOUT rather than a mood: settings stands
          two columns wide, and 36rem split in half is two columns of nothing.
          `wide` stops at content on the phone, where a short fleet otherwise left
          the glass below the last row as blank paper. `split` is a search: `wide`
          on a desk, `full` on a phone.

           A dialog that stands in ONE SESSION is the third, and it is a PLACE rather than
           a size: its layer is the session pane, not the window, so the box takes all of
           it. The question rectangle inside a pane is a small window in the middle of one.

          The scrim is settings' own — its width (`sm:max-w-xl`) and its fade, which
          arrives rather than snaps on. What it no longer carries is PAINT. Reported,
          with settings open over a live session: every arriving message made the picker
          inside the dialog flicker. A `backdrop-filter` re-rasterises everything it
          covers and everything stacked above it whenever the page beneath changes, and
          a streaming transcript changes on nearly every frame — so the blur dragged the
          dialog and its open lists through the transcript's repaint. The ink wash went
          with it, by the same call: a dialog stands OVER the application without
          painting on it, and every box carries its own paper. */}
      <div
        ref={edgeBack}
        className={`flex w-full flex-col ${boxWidth} ${boxHeight}`}
        role="presentation"
        onClick={(event) => event.stopPropagation()}
      >
        <IsContentSheet.Provider value={stopsAtContent}>{children}</IsContentSheet.Provider>
      </div>
    </div>,
    portalHost,
  );
}

/**
 * THE HEADER OF EVERY SURFACE THAT OPENS OVER ANOTHER, and there is only one of it.
 *
 * There were seven, and no two agreed. Two heights (36px and 48px), two alignments
 * (a centred title in `DialogFrame` and the artifact overlay; a left title with a
 * subtitle in machine settings, application settings, the model picker and the paste
 * editor), two paddings, and four close buttons hand-built at the call site in two
 * different boxes — none of them the `CloseButton` this file says is the only way out.
 *
 * Left wins, because it is the only one of the two shapes that can hold a SUBTITLE,
 * and four of the seven needed one — the gateway a setting belongs to, the model
 * currently pinned, which pasted block is being edited. Centring also cost `px-12` of
 * dead space on both sides to clear a close button that is welded to one of them.
 *
 * The band is the list's own (`min-h-12 mouse:min-h-9`), so a dialog's header and a
 * machine's header are the same height on the same screen. The frame and band have
 * square corners; the lower edge stays full width so the scrolling body meets it
 * on one exact seam.
 */
/**
 * The way out as ONE value: the handler and the name that goes with it, or nothing
 * at all. A surface whose own `onClose` is optional spreads this, so the pair can
 * never come apart on the way down — an unnamed X is a screen reader saying
 * "button" and nothing else.
 */
export function closeWith(
  onClose: (() => void) | undefined,
  label: string,
): { onClose: () => void; closeLabel: string } | { onClose?: undefined; closeLabel?: undefined } {
  return onClose ? { onClose, closeLabel: label } : {};
}

/**
 * The header of an app that fills a pane beside the chat, drawn like the tab bar of
 * the T3 Code diff panel: a light row with the app's name as a chip, its state, its
 * verbs and the way out. A pane stands beside the chat, not over it, so it does not
 * wear the dark band of a dialog.
 */
export function PaneHeader({
  title,
  subtitle,
  leading,
  actions,
  wrapActions = false,
  onClose,
  closeLabel,
}: {
  title: ReactNode;
  subtitle?: ReactNode;
  /** A Back control before the name. */
  leading?: ReactNode;
  /** `BandButton` cells; the header draws them as 28px squares. */
  actions?: ReactNode;
  wrapActions?: boolean;
  onClose?: () => void;
  closeLabel?: string;
}) {
  return (
    // The height of the session header beside it, so the way out stands on the line of
    // the header's icons (user report: the close button stood 4px higher).
    <header role="presentation" className={`pane-header flex shrink-0 items-center gap-1 px-2 text-fg ${wrapActions ? 'app-header-wrap min-h-13' : 'h-13'}`}>
      {leading}
      <h2 className="pane-header-title flex h-6 min-w-0 shrink items-center rounded-none bg-hover px-2 text-[12px] leading-4 font-medium">
        <span className={wrapActions ? '[overflow-wrap:anywhere]' : 'truncate'}>{title}</span>
      </h2>
      {subtitle && (
        <div className="pane-header-title min-w-0 truncate px-1 text-[12px] leading-4 text-dialog-hint">{subtitle}</div>
      )}
      <span className="flex-1" />
      {actions}
      {onClose && closeLabel && <CloseButton label={closeLabel} onClick={onClose} />}
    </header>
  );
}

export function DialogHeader({
  title,
  titleId,
  subtitle,
  subtitleId,
  wrapActions = false,
  isTitleHidden = false,
  isTitleTruncated = false,
  actions,
  closeLabel,
  onClose,
  isUnderNotch = false,
  isStacked = false,
  isCloseLeading = false,
  isWindowTop = false,
  leading,
  className = '',
}: {
  title: ReactNode;
  /** For a surface labelled by `aria-labelledby` rather than `aria-label`. */
  titleId?: string;
  subtitle?: ReactNode;
  subtitleId?: string;
  wrapActions?: boolean;
  /** Keep the title accessible without a visible headline above the subtitle. */
  isTitleHidden?: boolean;
  /** Keep a filename on one line. The full title remains accessible. */
  isTitleTruncated?: boolean;
  /**
   * What this band OFFERS, standing between the name and the way out: `BandButton`
   * cells, and nothing else. A dialog's own verbs used to be a docked footer under
   * the body — the model picker's `Refresh` and `Manage providers` sat a screenful
   * of empty panel below the last row they act on. In the band they are cells of
   * the same run the ✕ ends, so all three are the band's height and one hairline
   * apart.
   */
  actions?: ReactNode;
  /** The way out. Both halves travel together — see the union below. */
  /**
   * This band is the TOP of the screen, so it clears the notch itself. The desktop
   * has no inset to clear and drops the padding again.
   *
   * THE INSET STANDS ABOVE THE BAND'S OWN ROW, NEVER INSIDE IT (`box-content`).
   * `min-h-12` is a BORDER-BOX minimum, so the safe-area padding was SUBTRACTED from
   * the band: measured on the image viewer at 390px with a 47px top inset, the band
   * came out 77px instead of 47+48, its row collapsed to the 30px the title happened
   * to need, and `CloseButton isBand` — which stretches to that row — shipped 48x30
   * instead of the 48x48 square it is on every other header, under the app's own
   * 44px minimum for the one gesture that leaves a screen. Reported as the heading
   * having the wrong height and the close being a different box from everywhere else.
   */
  isUnderNotch?: boolean;
  /**
   * This band opens OVER another dialog's band, so it draws the hairline that
   * tells the two of them apart — an artifact opened inside the artifacts sheet.
   */
  isStacked?: boolean;
  /**
   * A file viewer leads with the way out and ends with the file's verbs, as Preview,
   * Quick Look and every PDF reader do. The close then never stands one cell from Share,
   * where a slip of the pointer closed the file instead of sending it. The leading way out
   * is a back chevron: it returns to the screen under the viewer.
   */
  isCloseLeading?: boolean;
  /**
   * This band covers the app bar at the top of the window, so it takes the app bar's
   * part on the macOS desktop: it has the app bar's height, makes room for the traffic
   * lights and drags the window.
   */
  isWindowTop?: boolean;
  /** A `BandButton` cell before the title, such as Back to the chat. */
  leading?: ReactNode;
  /** Placement only; the band's own face is fixed. */
  className?: string;
} & (
  | {
      onClose: () => void;
      /**
       * The way out is icon-only, so its name is not optional, and three of these
       * bands can stand over one another: a plain "Close" names all three the same
       * and a screen reader cannot tell the human which one it is on. Say what it
       * closes — "Close model picker", "Close report.pdf".
       */
      closeLabel: string;
    }
  | { onClose?: undefined; closeLabel?: undefined }
)) {
  return (
    <header
      role="presentation"
      data-tauri-drag-region={isWindowTop || undefined}
      className={`flex min-h-12 shrink-0 items-stretch overflow-hidden bg-dialog-title text-dialog-title-foreground mouse:min-h-9 ${
        isUnderNotch ? 'box-content pt-[env(safe-area-inset-top)] sm:pt-0' : ''
      } ${isWindowTop ? 'titlebar:min-h-12 titlebar:pl-20' : ''} ${isStacked ? 'border-t border-dialog-title-foreground/20' : ''} ${wrapActions ? 'app-header-wrap' : ''} ${className}`}
    >
      {isCloseLeading && onClose && closeLabel && (
        <CloseButton isBand isLeading label={closeLabel} onClick={onClose} />
      )}
      {leading}
      <div data-tauri-drag-region={isWindowTop || undefined} className={`min-w-0 flex-1 self-center py-1.5 ${LIST_EDGE}`}>
        {/* File names keep one row. Questions can wrap to three lines. */}
        <h2
          id={titleId}
          className={
            isTitleHidden
              ? 'sr-only'
              : `font-mono text-title font-semibold tracking-normal ${isTitleTruncated ? 'truncate' : 'line-clamp-3'}`
          }
          title={typeof title === 'string' ? title : undefined}
        >
          {title}
        </h2>
        {subtitle && (
          <Text id={subtitleId} as="p" variant="meta" tone="inherit" className="truncate">
            {subtitle}
          </Text>
        )}
      </div>
      {/* What the band OFFERS, before the way out and in cells of the band's own:
          welded by the same hairline, standing the band's full height. */}
      {actions}
      {/* The two travel together by type; the second test is what TypeScript needs
          to see it, because a destructured union does not narrow on its own. */}
      {!isCloseLeading && onClose && closeLabel && (
        <CloseButton isBand label={closeLabel} onClick={onClose} />
      )}
    </header>
  );
}

export function DialogFrame({
  title,
  subtitle,
  describeWithSubtitle = false,
  wrapActions = false,
  isTitleHidden = false,
  actions,
  leading,
  children,
  footer,
  onClose,
  closeLabel,
  manageFocus = false,
  className = '',
}: {
  title: string;
  /** The line under the title — which machine, which model, which paste. */
  subtitle?: ReactNode;
  describeWithSubtitle?: boolean;
  wrapActions?: boolean;
  /** Keep the title accessible without a visible headline above the subtitle. */
  isTitleHidden?: boolean;
  /**
   * What this band OFFERS, standing between the name and the way out: `BandButton`
   * cells, and nothing else. A dialog's own verbs used to be a docked footer under
   * the body — the model picker's `Refresh` and `Manage providers` sat a screenful
   * of empty panel below the last row they act on. In the band they are cells of
   * the same run the ✕ ends, so all three are the band's height and one hairline
   * apart.
   */
  actions?: ReactNode;
  leading?: ReactNode;
  children: ReactNode;
  footer?: ReactNode;
  onClose?: () => void;
  /**
   * What LEAVING does, when it is not simply "Close <title>": the human-input
   * dialog's way out CANCELS the request it is asking about.
   */
  closeLabel?: string;
  /** Keep Tab and Escape in the dialog and return focus to the opener on close. */
  manageFocus?: boolean;
  className?: string;
}) {
  const frame = useRef<HTMLElement>(null);
  const subtitleId = useId();
  const description = describeWithSubtitle && subtitle ? subtitleId : undefined;
  useLayoutEffect(() => {
    if (!manageFocus) return;
    const node = frame.current;
    if (!node) return;
    const opener = node.ownerDocument.activeElement;
    if (!node.contains(opener)) node.focus({ preventScroll: true });
    return () => {
      if (opener instanceof HTMLElement && opener.isConnected && !node.contains(opener)) {
        opener.focus({ preventScroll: true });
      }
    };
  }, [manageFocus]);

  const dialogKey = (event: KeyboardEvent<HTMLElement>) => {
    if (event.defaultPrevented || event.nativeEvent.isComposing) return;
    const dialog = event.currentTarget;
    if (!dialog.contains(event.target as Node)) return;
    if (event.key === 'Escape' && onClose) {
      event.preventDefault();
      event.stopPropagation();
      onClose();
    } else if (event.key === 'Tab') {
      const tabs = [...dialog.querySelectorAll<HTMLElement>(
        'button, input, select, textarea, a[href], [tabindex], [contenteditable="true"]',
      )].filter((node) => node.tabIndex >= 0 && !node.matches(':disabled') && node.getClientRects().length !== 0);
      const index = tabs.indexOf(event.target as HTMLElement);
      if (!tabs.length || index === -1 || (event.shiftKey ? index === 0 : index === tabs.length - 1)) {
        event.preventDefault();
        (event.shiftKey ? tabs.at(-1) : tabs[0])?.focus();
      }
    }
  };

  // A sheet that stops at its content starts partway down the glass, so the notch
  // is not above it and the top inset is dead space (`IsContentSheet`).
  const isContentSheet = useContext(IsContentSheet);
  return (
    <section
      className={`flex min-h-0 flex-1 flex-col overflow-hidden rounded-none border-t border-accent bg-panel ${
        isContentSheet ? '' : 'pt-[env(safe-area-inset-top)]'
      } pb-[env(safe-area-inset-bottom)] transition-[opacity,transform,translate,scale,rotate] duration-300 ease-[cubic-bezier(0.22,0.61,0.36,1)] starting:translate-y-full starting:opacity-0 motion-reduce:transition-none sm:border sm:border-dialog-edge sm:pt-0 sm:pb-0 sm:shadow-float sm:duration-200 sm:starting:translate-y-2 ${manageFocus ? 'outline-none' : ''} ${wrapActions ? 'app-header-container' : ''} ${className}`}
      role="dialog"
      aria-modal="true"
      aria-label={title}
      aria-describedby={description}
      {...(manageFocus ? { ref: frame, tabIndex: -1, onKeyDown: dialogKey } : {})}
    >
      {/* A dialog knows its own title, so it is never told the name of its own way
          out — five surfaces used to hand a screen reader the same two words. */}
      <DialogHeader
        title={title}
        leading={leading}
        subtitle={subtitle}
        subtitleId={description}
        wrapActions={wrapActions}
        isTitleHidden={isTitleHidden}
        actions={actions}
        {...closeWith(onClose, closeLabel ?? `Close ${title}`)}
      />
      {/* A COLUMN, so a dialog that lays out its own regions gets a scrolling body and
          a docked footer. It used to be one plain scroll box: "Manage projects" put its
          own `flex-1` list and its own `New folder` / `Use project` footer inside it,
          nothing established a column, so the list grew to its content and the two verbs
          the sheet exists for scrolled off the bottom of it. */}
      <div className="flex min-h-0 flex-1 flex-col overflow-y-auto overscroll-contain border-t border-edge-strong">
        {children}
      </div>
      {footer && (
        <footer className="shrink-0 border-t border-edge-strong bg-panel-2 px-4 py-2 font-mono text-meta text-dialog-hint">
          {footer}
        </footer>
      )}
    </section>
  );
}

/** Shared frame vocabulary; the app and terminal use the same cadence. */
const SPINNER_FRAMES: Readonly<Record<string, readonly string[]>> = Object.fromEntries(
  viewSchema.$defs.spinner_variant.oneOf.map((variant) => [variant.const, variant['x-vis-frames']]),
);

// One LITERAL class per frame: Tailwind scans source text, so a computed
// `[animation-delay:-${i}00ms]` would never be emitted. The delay is negative
// so every frame is already mid-cycle on the first paint — a positive delay
// would show all ten glyphs stacked until their turn came round.
const SPINNER_DELAYS = [
  '[animation-delay:-1000ms]',
  '[animation-delay:-900ms]',
  '[animation-delay:-800ms]',
  '[animation-delay:-700ms]',
  '[animation-delay:-600ms]',
  '[animation-delay:-500ms]',
  '[animation-delay:-400ms]',
  '[animation-delay:-300ms]',
  '[animation-delay:-200ms]',
  '[animation-delay:-100ms]',
];

/**
 * The waiting spinner: ten frames stacked in one grid cell, cross-faded by the
 * `spinner-frame` keyframe (see `index.css`).
 *
 * It carries NO timer. The JS version this replaces re-rendered ten times a
 * second and, through the `absolute inset-0` shell, forced a whole-document
 * relayout on every frame — about a fifth of the WebKit main thread on an
 * otherwise idle iOS screen. Here the box is fixed and only `opacity` moves.
 */
export function Spinner({
  tone = 'inherit',
  variant = 'braille',
  className = '',
}: {
  /**
   * `accent` is the app's waiting ink: a spinner that reports work in the amber
   * the rest of the screen uses for it. `inherit` takes the ink of the line it
   * rides, which is what a spinner inside a sentence wants.
   */
  tone?: 'inherit' | 'accent';
  variant?: 'braille' | 'dots' | 'line' | 'pulse';
  /** Placement only; the frames' own face is fixed. */
  className?: string;
}) {
  const ink = tone === 'accent' ? 'text-accent-ink' : '';
  return (
    <span aria-hidden="true" className={`inline-grid ${ink} ${className}`}>
      {SPINNER_FRAMES[variant].map((frame, index) => (
        <span
          key={index}
          className={`col-start-1 row-start-1 animate-spinner-frame opacity-0 motion-reduce:hidden ${SPINNER_DELAYS[index]}`}
        >
          {frame}
        </span>
      ))}
      <span className="col-start-1 row-start-1 hidden motion-reduce:block">●</span>
    </span>
  );
}

/** The shared leading inset for dialog bands and navigator rows. */
export const LIST_EDGE = 'pl-3 sm:pl-4';
/**
 * RUNNING PROSE, and the app has exactly ONE native fallback rule for it.
 *
 * Reasoning, answers, speech and user requests share a reading column. Native
 * justification aligns it, with hyphenation and balanced wrapping on narrow screens.
 * `JustifiedProse` sets a line ragged only where its gaps would open too wide.
 */
export const PROSE = 'hyphens-auto [hyphenate-limit-chars:6_3_3] text-justify text-pretty';
