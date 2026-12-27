import type { ViewTone } from './wire.generated';

/**
 * The ink of a tone MARK. Words beside a mark keep the body ink, because text never
 * wears a data colour. A mark that says "nothing happened yet" steps back to the hint.
 */
export const MARK_INK: Record<ViewTone, string> = {
  idle: 'text-dialog-hint',
  running: 'text-accent-ink',
  ok: 'text-ok',
  warn: 'text-warn',
  error: 'text-err',
};

/** The tone as a WORD, so a state reads without colour and without the icon (#417). */
export const TONE_WORD: Record<ViewTone, string> = {
  idle: 'Waiting',
  running: 'Running',
  // Neutral: an ok status is not a test verdict, and "Passed" read as one (#430).
  ok: 'OK',
  warn: 'Warning',
  error: 'Failed',
};

/** The ink of a lane's bar: the tone mark's colour, filled. */
export const BAR_INK: Record<ViewTone, string> = {
  idle: 'bg-dialog-hint',
  running: 'bg-accent-ink',
  ok: 'bg-ok',
  warn: 'bg-warn',
  error: 'bg-err',
};
