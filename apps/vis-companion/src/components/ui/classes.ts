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
 * A single-line form field: one 32px touch / 28px pointer face in every location.
 * The wrapper extends touch reach to 44px without intercepting native caret placement.
 * Optional icon/action slots share this geometry; className only positions the field.
 * Chat composers and inline title editing keep their separate controls.
 */
export const fieldClass = 'block w-full rounded-none border border-field-edge bg-input font-mono text-white transition-[border-color,box-shadow] duration-150 placeholder:text-dialog-hint focus:border-accent focus:outline-none focus:ring-1 focus:ring-accent/30 motion-reduce:transition-none';
