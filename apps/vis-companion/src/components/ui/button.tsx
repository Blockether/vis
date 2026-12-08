/**
 * THE CONTROL VOCABULARY. Every pressable thing in the app is one of these, and a
 * screen COMPOSES them — a screen never paints a control of its own.
 *
 * How a control is made in the files in this folder, in order:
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
 */
import { forwardRef, type ButtonHTMLAttributes, type ReactNode } from 'react';
import { holdPageSelection, useTapPress } from '../../lib/use-tap-press';
import { ChevronIcon, CloseIcon, SidebarIcon } from '../icons';
import { BAND_EDGE_CLASS, iconControlClass } from './classes';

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
 * "THERE IS MORE OF THIS", and there is only one of it.
 *
 * A RULE WITH THE WORDS STANDING IN IT, because what is hidden is a CUT: the
 * line is where the content stops and the words say how much stopped there. It
 * used to be a boxed bar wearing an arrow, while the activity band spelled the
 * same promise three other ways — a chevron, a bare `+2 more lines`, a
 * guillemet — so one fact wore four marks and none of them was the shape of a
 * cut. The terminal client also draws this rule in `apps/vis-tui`.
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
 * The PRESS itself is `useTapPress`: this strip is tapped with the
 * keyboard up more than anything else in the app, and on iOS a tap is not
 * reliably a `click`.
 */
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
   * This band close is the FIRST cell, before the title. A leading way out goes back to
   * the screen under it, so it draws the back chevron, not the ✕. The chevron stands on
   * the list edge (12px), as `ParentMark` does in the session header; it has no rule.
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
            ? 'w-12 justify-items-start self-stretch pl-3 mouse:w-9'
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
 * Text actions fill the band, with no dividing rule between cells. Supplying `label`
 * makes the action a bare icon in a full-height, borderless touch target.
 * Keyboard focus underlines it; primary intent never adds a circle.
 *
 * A CELL WITH SOMETHING TO COMMIT WEARS THE ACCENT (`isPrimary`). The accent exists
 * only while the commit is live; a disabled cell drops it instead of dimming a false
 * promise.
 *
 * The accent fills the cell, and only the label takes the accent ink.
 */
export function BandButton({
  className = '',
  isPrimary = false,
  label,
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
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
          : `px-3 transition-colors duration-150 motion-reduce:transition-none sm:px-4 mouse:px-3 ${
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
