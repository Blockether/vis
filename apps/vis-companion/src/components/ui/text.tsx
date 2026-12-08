import { useContext, type HTMLAttributes, type ReactNode } from 'react';
import { BAND_NAME } from './classes';
import { CompactText } from './text-context';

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
