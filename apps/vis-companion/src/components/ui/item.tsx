import {
  forwardRef,
  useContext,
  useRef,
  type ButtonHTMLAttributes,
  type HTMLAttributes,
  type KeyboardEvent,
  type ReactNode,
} from 'react';
import { iconControlClass } from './classes';
import { IsNestedChoice } from './item-context';
import { Text } from '@/components/ui/text';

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
          <Text variant="option" ink="inherit" className="min-w-0 truncate">
            {title}
          </Text>
          {sub && (
            <Text
              variant="meta"
              ink={isSelected ? 'inherit' : 'default'}
              className="ml-auto min-w-0 truncate"
            >
              {sub}
            </Text>
          )}
        </>
      ) : (
        <span className="min-w-0">
          <Text variant="option" ink="inherit" className="block truncate">
            {title}
          </Text>
          {sub && (
            <Text
              variant="meta"
              ink={isSelected ? 'inherit' : 'default'}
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
