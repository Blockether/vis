import { createPortal } from 'react-dom';
import { SettingsPage } from '@/lib/ui/settings-page';
import { Children, useContext, useEffect, useRef, useState, type ReactNode } from 'react';
import { SettingsHeader } from '@/components/SettingsHeader/SettingsHeader';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Text } from '@/components/Text/Text';
import { SettingsBandsOpen, SettingsNested } from '@/lib/ui/settings-layout-context';

type HeaderDisclosure = {
  isOpen: boolean;
  onToggle: () => void;
  /** What the fold is called to a screen reader. */
  label: string;
};

type SettingsPanelProps = {
  title: string;
  titleStatus?: ReactNode;
  titleVariant?: 'label' | 'group' | 'band';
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
};

function usePanelFold({ title, isFoldable, disclosure, defaultOpen }: SettingsPanelProps, hasBody: boolean, isNested: boolean) {
  // EVERY BAND WITH A BODY FOLDS, AND STARTS FOLDED. Settings opens as a short list
  // of names, and the reader opens only the band they came for. A band with only a
  // header, such as a lone switch, has nothing to hide and shows no chevron.
  const bandsOpen = useContext(SettingsBandsOpen);
  const [isOwnOpen, setOwnOpen] = useState(defaultOpen ?? bandsOpen);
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
  return { fold, sectionRef, pressFold, openBand, revealGrown };
}

function panelTitle({ title, titleStatus, titleVariant, note, meta }: SettingsPanelProps, level: number, asSpan: boolean, namedInHeader: boolean, isNested: boolean) {
  const TitleContainer = asSpan ? 'span' : 'div';
  const TitleHeading = asSpan ? 'span' : level === 3 ? 'h3' : level === 4 ? 'h4' : 'h5';
  return (
    <TitleContainer className="flex min-w-0 flex-auto flex-wrap items-baseline gap-x-(--layout-md) gap-y-(--layout-xs)">
      {!namedInHeader && <Text
        as={TitleHeading}
        variant={titleVariant ?? (isNested ? 'group' : 'band')}
        role="heading"
        aria-level={level}
        className={`min-w-0 truncate ${note ? '' : 'flex-auto'}`}
      >
        {title}{titleStatus}
      </Text>}
      {note && (
        <Text variant="meta" className="min-w-0 flex-auto slant-aside [overflow-wrap:anywhere]">({note})</Text>
      )}
      {meta && (
        <span className="ms-auto min-w-0 max-w-full break-words text-right">
          <Text variant="setting-value">{meta}</Text>
        </span>
      )}
    </TitleContainer>
  );
}

function PanelCard({ sectionRef, namedInHeader, actions, titleBlock, hasBody, panel }: {
  sectionRef: React.RefObject<HTMLElement | null>;
  namedInHeader: boolean;
  actions: HTMLDivElement | null;
  titleBlock: ReactNode;
  hasBody: boolean;
  panel: SettingsPanelProps;
}) {
  const { action, meta, note, children } = panel;
  return (
    <section ref={sectionRef} className="min-w-0 pt-(--layout-sm) first:pt-0">
      {namedInHeader && action && actions && createPortal(action, actions)}
      {(!namedInHeader || meta || note) && (
        <header className="flex min-h-(--layout-row) items-center gap-(--layout-gap) px-(--layout-gutter)">
          {titleBlock}
          {!namedInHeader && action}
        </header>
      )}
      {hasBody && (
        <div className="overflow-hidden bg-panel">
          <SettingsNested.Provider value>{children}</SettingsNested.Provider>
        </div>
      )}
    </section>
  );
}

export function SettingsPanel(props: SettingsPanelProps) {
  const { title, titleVariant, headingLevel = 4, meta, note, action, children } = props;
  const isNested = useContext(SettingsNested);
  const page = useContext(SettingsPage);
  const isCard = page !== null && !isNested;
  const hasBody = Children.toArray(children).length > 0;
  const { fold, sectionRef, pressFold, openBand, revealGrown } = usePanelFold(props, hasBody, isNested);
  const level = isNested ? headingLevel + 1 : headingLevel;
  const namedInHeader = isCard && title === page.title;
  const titleBlock = panelTitle(props, level, Boolean(fold) && !isCard, namedInHeader, isNested);
  if (isCard) {
    return <PanelCard sectionRef={sectionRef} namedInHeader={namedInHeader} actions={page.actions}
      titleBlock={titleBlock} hasBody={hasBody} panel={props} />;
  }
  if (isNested && !fold && !action && !meta && !note) {
    return (
      <section className="min-w-0 bg-panel">
        <header className="flex min-h-(--layout-row) items-center gap-(--layout-gap) px-(--layout-gutter)">
          <Text as={level === 4 ? 'h4' : 'h5'} variant={titleVariant ?? 'group'} aria-level={level} className="break-words">{title}</Text>
        </header>
        <div>{children}</div>
      </section>
    );
  }
  return (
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
                onKeyDownCapture={(event) => {
                  if (!event.repeat && (event.key === 'Enter' || event.key === ' ')) openBand();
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
      {fold ? (
        <CollapsibleContent open={fold.isOpen} onOpened={revealGrown} className="settings-expanded empty:hidden">
          {children}
        </CollapsibleContent>
      ) : (
        <div className="overflow-hidden empty:hidden">
          {children}
        </div>
      )}
    </section>
  );
}
