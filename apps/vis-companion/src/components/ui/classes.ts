// The button owns the whole hit area, including the ink of its icon.
export const buttonControlClass =
  'cursor-pointer disabled:cursor-not-allowed aria-disabled:cursor-not-allowed [&_svg]:pointer-events-none';

export const settingsRowHeight = 'min-h-11 mouse:min-h-8';

// Icon controls never draw an enclosing border, ring or circular face. Keyboard
// focus adds an underline instead, and in a header it inverts the cell (`index.css`);
// the hit target remains independent of the glyph.
export const iconControlClass =
  'icon-control relative border-0 rounded-none focus-visible:outline-none before:pointer-events-none before:absolute focus-visible:before:inset-x-1 focus-visible:before:bottom-0 focus-visible:before:h-0.5 focus-visible:before:bg-current focus-visible:before:content-[""]';

/**
 * Execution names share one semibold weight, whether static or pressable.
 * Font size and primary ink match transcript text; counts stay secondary.
 */
export const BAND_NAME = 'font-semibold tracking-[0.06em]';
// Step labels (THINKING, CODE, RESULT, ACTIVITY) stay quiet: the content is the news.
export const THINKING_LABEL = `font-mono text-ui ${BAND_NAME} text-dialog-hint`;

/**
 * A band edge spans the band height and includes the phone's safe area.
 * The back action and the sidebar toggle share this box. The glyph uses
 * the page ink so the navigation bar keeps the band's own fill.
 */
export const BAND_EDGE_CLASS = `${iconControlClass} grid w-[calc(2.75rem+env(safe-area-inset-left))] shrink-0 place-items-center bg-transparent pl-[env(safe-area-inset-left)] text-white transition-[color,transform,translate,scale,rotate] duration-150 enabled:hover:text-accent-ink active:scale-[0.96] motion-reduce:transition-none mouse:w-[calc(2.5rem+env(safe-area-inset-left))]`;

// The frame and focus ring are the same for single-line and multiline fields.
export const fieldClass = 'block w-full rounded-none border border-field-edge bg-input font-mono text-white transition-[border-color,box-shadow] duration-150 placeholder:text-dialog-hint focus:border-accent focus:outline-none focus:ring-1 focus:ring-accent/30 motion-reduce:transition-none';
