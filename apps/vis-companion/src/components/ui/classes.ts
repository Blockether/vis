// The role of an icon. `tokens.css` sets the size of each role for a finger and for a mouse.
export const iconSize = {
  action: 'size-(--vis-icon-action)',
  row: 'size-(--vis-icon-row)',
  mark: 'size-(--vis-icon-mark)',
  chip: 'size-(--vis-icon-chip)',
  text: 'size-(--vis-icon-text)',
} as const;

// The button owns the whole hit area, including the ink of its icon.
export const buttonControlClass =
  'cursor-pointer disabled:cursor-not-allowed aria-disabled:cursor-not-allowed [&_svg]:pointer-events-none';
// A short action keeps a readable width even in a shrink-to-fit group.
export const textControlWidth = 'min-w-[max(var(--layout-compact-min),var(--vis-control-min-width,4rem))]';
export const pickerFrame = 'picker-height border border-field-edge';

// Icon controls never draw an enclosing border, ring or circular face. Keyboard
// focus adds an underline. The hit target remains independent of the glyph. The control
// sets the size of its glyph, so two controls in one bar cannot differ.
export const iconControlClass =
  'icon-control relative p-0 [&_svg]:size-(--vis-icon-action) bg-transparent border-0 rounded-none focus-visible:outline-none before:pointer-events-none before:absolute focus-visible:before:inset-x-1 focus-visible:before:bottom-0 focus-visible:before:border-b focus-visible:before:border-current focus-visible:before:content-[""]';

/** One font for the footer titles: the phase line, `Queued` and `Team`. */
export const FOOTER_TITLE = 'face-app type-turn-meta emphasis-regular slant-aside';

/**
 * Execution names share one semibold weight, whether static or pressable.
 * Font size and primary ink match transcript text; counts stay secondary.
 */
export const BAND_NAME = 'emphasis-heading spacing-band';
// Step labels (THINKING, CODE, RESULT, ACTIVITY) stay quiet: the content is the news.
export const THINKING_LABEL = `face-app type-control-detail ${BAND_NAME} text-dialog-hint`;

/**
 * A band edge spans the band height and includes the phone's safe area.
 * The back action and the sidebar toggle share this box. The glyph uses
 * the page ink so the navigation bar keeps the band's own fill.
 */
export const BAND_EDGE_CLASS = `${iconControlClass} grid w-[calc(2.75rem+env(safe-area-inset-left))] shrink-0 place-items-center bg-transparent [&>svg]:ml-(--layout-safe-left) text-white transition-colors enabled:hover:text-accent-ink motion-reduce:transition-none mouse:w-[calc(2.5rem+env(safe-area-inset-left))]`;

// The frame and focus ring are the same for single-line and multiline fields.
export const fieldClass = 'block w-full min-w-0 rounded-none border-0 bg-input px-(--layout-field-inset) face-app type-field text-white placeholder:text-dialog-hint caret-accent-ink focus:outline-none disabled:text-muted';
