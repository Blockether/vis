import { Children, createContext, useContext, useEffect, useRef, useState, useSyncExternalStore, type ReactNode } from 'react';

import { Fold, SettingsHeader, Text } from '../../components/ui';

export function FormLabel({
  label,
  hint,
  children,
}: {
  label: string;
  hint?: string;
  children: ReactNode;
}) {
  return (
    <label className="block space-y-1">
      <Text variant="label" className="block">
        {label}
      </Text>
      {children}
      {hint && (
        <Text variant="description" className="block">
          {hint}
        </Text>
      )}
    </label>
  );
}

/** WHERE THE DIALOG'S TWO COLUMNS STAND SIDE BY SIDE: the same `sm:` the settings
 *  grid stacks at, so the fold and the layout it serves can never disagree. */
const WIDE_COLUMNS = '(min-width: 640px)';

const subscribeWideColumns = (onStoreChange: () => void) => {
  const media = window.matchMedia?.(WIDE_COLUMNS);
  media?.addEventListener('change', onStoreChange);
  return () => media?.removeEventListener('change', onStoreChange);
};

/** True once there is room for both of the dialog's columns beside each other. */
const useWideColumns = () =>
  useSyncExternalStore(
    subscribeWideColumns,
    () => window.matchMedia?.(WIDE_COLUMNS).matches ?? false,
  );

type HeaderDisclosure = {
  isOpen: boolean;
  onToggle: () => void;
  /** What the fold is called to a screen reader. */
  label: string;
};

/** Settings owned by this companion installation, never by a gateway. */
/**
 * ONE COLUMN OF SETTINGS, and the dialog has two of them.
 *
 * A column is the level ABOVE a `SettingsPanel`: it says whose settings these are —
 * this copy of Vis, or the machine — and every band under it belongs to that owner.
 * It is the sentence the two dialogs used to spend a whole header band saying.
 *
 * A BAND NAMES ITS GROUP AND NEVER EXPLAINS IT. Both levels took a `description`
 * under the title, and every one of them said what the rows under it already say
 * — "every palette Vis ships" over the list of palettes, "how many sessions a
 * project lists" over 5/10/15 — so a group of 48px rows opened with two lines of
 * grey prose nobody reads twice. Reported over this screen as pointless; the prop
 * went with the last three call sites that used it.
 */

export function SettingsColumn({
  title,
  context,
  meta,
  action,
  disclosure,
  children,
}: {
  title: string;
  /** What the column's bands are about now, in quiet type after the title. */
  context?: string;
  meta?: ReactNode;
  /** One icon action; the header owns its alignment and trailing space. */
  action?: ReactNode;
  /**
   * The fold to expose while the two columns stack on a phone, or nothing where
   * they stand beside each other. `ProjectCrumb`'s shape: the caller owns the
   * state, the band carries the chevron.
   */
  disclosure?: HeaderDisclosure;
  children: ReactNode;
}) {
  // The fold lives ONLY where the columns stack — below the same `sm:` that makes
  // the dialog one column wide. Beside each other there is nothing to fold, and a
  // chevron on a band that hides nothing is one more lie on the screen.
  const isWide = useWideColumns();
  const fold = disclosure && !isWide ? disclosure : null;
  const body = (
    // Separate panels inside the column; the settings grid separates columns.
    // Side by side, the last band also gets a rule, so it does not look open at the end.
    // Stacked, the grid rule follows the column. No trailing rule above the bottom safe area.
    <div className="min-w-0 divide-y divide-edge sm:min-h-0 sm:flex-1 sm:overflow-y-auto sm:overscroll-contain sm:[&>:last-child]:border-b sm:[&>:last-child]:border-edge-strong">
      {children}
    </div>
  );
  const TitleContainer = fold ? 'span' : 'div';
  const TitleHeading = fold ? 'span' : 'h3';
  const titleBlock = (
    <TitleContainer className="flex min-w-0 flex-auto flex-wrap items-baseline gap-x-3 gap-y-1">
      <Text
        as={TitleHeading}
        variant="page"
        role="heading"
        aria-level={3}
        className="min-w-0 flex-auto truncate"
      >
        {title}
        {context && <span className="font-normal text-dialog-hint"> › {context}</span>}
      </Text>
      {meta && (
        <span className="ms-auto min-w-0 max-w-full break-words text-right">
          <Text variant="meta">{meta}</Text>
        </span>
      )}
    </TitleContainer>
  );
  return (
    <section className="flex min-w-0 flex-col sm:min-h-0">
      <header className="min-w-0 shrink-0 border-b border-edge-strong bg-level-machine">
        <SettingsHeader action={action} disclosure={fold}>
          {titleBlock}
        </SettingsHeader>
      </header>
      {fold ? <Fold isOpen={fold.isOpen}>{body}</Fold> : body}
    </section>
  );
}

/**
 * Whether settings bands without their own `defaultOpen` start open. Settings opens
 * with every band folded. A search opens them all, so a folded band cannot hide a match.
 */
export const SettingsBandsOpen = createContext(false);
/**
 * Whether a panel stands inside a section band. Such a panel is a subsection: it does not
 * fold, and its name is one heading level lower.
 */
export const SettingsNested = createContext(false);
/** One section band: every settings panel inside it is a subsection. */
export function SettingsSection({
  title,
  headingLevel,
  action,
  defaultOpen,
  children,
}: {
  title: string;
  headingLevel?: 3 | 4;
  /** One icon action on the band; a press also opens the band. */
  action?: ReactNode;
  /** Opens the band at first, for a route that leads to it. */
  defaultOpen?: boolean;
  children: ReactNode;
}) {
  return (
    <SettingsPanel title={title} headingLevel={headingLevel} action={action} defaultOpen={defaultOpen}>
      <SettingsNested.Provider value>{children}</SettingsNested.Provider>
    </SettingsPanel>
  );
}
export function SettingsPanel({
  title,
  headingLevel = 4,
  meta,
  note,
  action,
  disclosure,
  defaultOpen,
  isFoldable,
  children,
}: {
  title: string;
  /** Heading level beneath the surrounding dialog or settings column. */
  headingLevel?: 3 | 4;
  meta?: ReactNode;
  /** A short fact for every row of the band, in small italic type in parentheses after the name. */
  note?: string;
  /** One icon action or switch; the header owns its alignment and trailing space. */
  action?: ReactNode;
  /** Makes the whole named band the disclosure target; the caller owns its state. */
  disclosure?: HeaderDisclosure;
  /** The first state of the band's own fold, when the caller gives no `disclosure`. */
  defaultOpen?: boolean;
  /** Folds a subsection too, so a long subsection starts folded under its band. */
  isFoldable?: boolean;
  children: ReactNode;
}) {
  // EVERY BAND WITH A BODY FOLDS, AND STARTS FOLDED. Settings opens as a short list
  // of names, and the reader opens only the band they came for. A band with only a
  // header, such as a lone switch, has nothing to hide and shows no chevron.
  const bandsOpen = useContext(SettingsBandsOpen);
  const isNested = useContext(SettingsNested);
  const [isOwnOpen, setOwnOpen] = useState(defaultOpen ?? bandsOpen);
  const hasBody = Children.toArray(children).length > 0;
  // A subsection shows its rows under its band, so only the band folds, unless it asks to fold.
  const fold = isNested && !isFoldable
    ? undefined
    : disclosure ??
      (hasBody
        ? {
            isOpen: isOwnOpen,
            onToggle: () => setOwnOpen((open) => !open),
            label: `${isOwnOpen ? 'Hide' : 'Show'} ${title}`,
          }
        : undefined);
  // A PRESS THAT OPENS A BAND SHOWS ITS BODY. The body opens below the header, so a
  // band at the end of a column opened out of view: reported over Diagnostics as a
  // band that did not open. Only a press scrolls; a search that opens every band does not.
  const sectionRef = useRef<HTMLElement>(null);
  const isRevealDue = useRef(false);
  const isFoldOpen = fold?.isOpen ?? false;
  // The body grows over 200ms, so the band also scrolls when that motion ends. It scrolls
  // only when the reader sees too little of the body: all of it, or a third of the window,
  // is enough. Reported over General: a band taller than the window always moved its
  // header to the top after the motion ended, so the column jumped up.
  const reveal = () => {
    const section = sectionRef.current;
    const header = section?.firstElementChild;
    const view = section?.ownerDocument.defaultView;
    if (!section || !header || !view) return;
    const start = header.getBoundingClientRect().bottom;
    const body = section.getBoundingClientRect().bottom - start;
    if (view.innerHeight - start >= Math.min(body, view.innerHeight / 3)) return;
    const isReduced = view.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
    section.scrollIntoView?.({ block: 'nearest', behavior: isReduced ? 'auto' : 'smooth' });
  };
  useEffect(() => {
    if (isFoldOpen && isRevealDue.current) reveal();
  }, [isFoldOpen]);
  const revealGrown = () => {
    if (isRevealDue.current) reveal();
    isRevealDue.current = false;
  };
  const pressFold = fold && {
    ...fold,
    onToggle: () => {
      isRevealDue.current = !fold.isOpen;
      fold.onToggle();
    },
  };
  // The band's own verb opens the band, so the form or result it adds is seen.
  // Opening twice changes nothing, so a click that follows a press is harmless.
  const openBand = () => {
    if (disclosure && !isNested) {
      if (!disclosure.isOpen) disclosure.onToggle();
    } else setOwnOpen(true);
  };
  const level = isNested ? headingLevel + 1 : headingLevel;
  const TitleContainer = fold ? 'span' : 'div';
  const TitleHeading = fold ? 'span' : level === 3 ? 'h3' : level === 4 ? 'h4' : 'h5';
  const titleBlock = (
    <TitleContainer className="flex min-w-0 flex-auto flex-wrap items-baseline gap-x-3 gap-y-1">
      <Text
        as={TitleHeading}
        variant={isNested ? 'group' : 'band'}
        role="heading"
        aria-level={level}
        className={`min-w-0 truncate ${note ? '' : 'flex-auto'}`}
      >
        {title}
      </Text>
      {note && (
        <span className="min-w-0 flex-auto truncate font-mono text-meta italic text-dialog-hint">({note})</span>
      )}
      {meta && (
        <span className="ms-auto min-w-0 max-w-full break-words text-right">
          <Text variant="meta">{meta}</Text>
        </span>
      )}
    </TitleContainer>
  );

  return (
    // A BAND, not a card. This section used to carry its own frame inside the
    // dialog's frame, so every settings group sat in a box inside a box — two
    // concentric hairlines 16px apart, and a third around each control inside it.
    // The dialog is the only box; a group is separated from the next by the one
    // rule its container divides on, exactly as a project is separated from the
    // next in the sessions list.
    <section ref={sectionRef} className="min-w-0 bg-panel">
      {/* A HEADER LINE IS NOT A COMPETITION FOR ONE ROW. The status used to be
          `shrink-0` beside the name, so it took its whole intrinsic width first
          and the name lived on what was left: measured on a 390px iPhone,
          "0 devices · via <relay host>" claimed 339 of 390, the title box
          collapsed to 15px and clipped to one syllable, the sentence under it
          wrapped one word per line, and the band grew 213px tall. The row WRAPS
          instead — the name is measured at its own width so a status that does
          not fit beside it drops to its own line. */}
      {/* The same centered header fits a lone switch without an empty body below. */}
      <header>
        <SettingsHeader
          action={
            action && (
              // An icon action presses on release (`useTapPress`), and iOS can drop
              // the click after it, so the release opens the band too.
              <span
                className="contents"
                onPointerUpCapture={(event) => {
                  if (event.button === 0) openBand();
                }}
                onClickCapture={openBand}
              >
                {action}
              </span>
            )
          }
          disclosure={pressFold}
        >
          {titleBlock}
        </SettingsHeader>
      </header>
      {/* A visible body owns one header divider; an empty body adds no second rule.
          A closed fold leaves the page when its close motion ends. */}
      {fold ? (
        <Fold isOpen={fold.isOpen} onOpened={revealGrown} className="divide-y divide-edge border-t border-edge-strong empty:hidden">
          {children}
        </Fold>
      ) : (
        <div className="overflow-hidden divide-y divide-edge border-t border-edge-strong empty:hidden">
          {children}
        </div>
      )}
    </section>
  );
}

/** How long a gateway may take to answer before its settings show a loading panel. */
const LOADING_DELAY_MS = 400;

/**
 * The one frame that stands for settings that have not arrived yet. A gateway that
 * answers within one beat shows no loading frame. A slow one shows this panel and
 * nothing else, so no section stands half built under it.
 */
export function SettingsLoading({ headingLevel }: { headingLevel?: 3 | 4 }) {
  const [isShown, setIsShown] = useState(false);
  useEffect(() => {
    const id = window.setTimeout(() => setIsShown(true), LOADING_DELAY_MS);
    return () => window.clearTimeout(id);
  }, []);
  if (!isShown) return null;
  return (
    <SettingsPanel title="Loading" headingLevel={headingLevel}>
      {/* `bg-panel-2` equals `bg-panel` in the shipped themes, so plain
          tinted blocks were an invisible skeleton — a blank hole where
          the settings should be. Bars are drawn in `--color-muted`. */}
      <div className="space-y-px bg-edge" role="status" aria-live="polite" aria-label="Loading settings">
        <div className="bg-panel px-4 py-2">
          <Text as="p" variant="description">
            Loading settings…
          </Text>
        </div>
        {['w-1/2', 'w-2/3', 'w-2/5'].map((width) => (
          <div key={width} className="animate-pulse bg-panel px-4 py-3.5 motion-reduce:animate-none">
            <span className={`block h-2.5 bg-muted/30 ${width}`} />
            <span className="mt-2 block h-1.5 w-1/4 bg-muted/20" />
          </div>
        ))}
      </div>
    </SettingsPanel>
  );
}
