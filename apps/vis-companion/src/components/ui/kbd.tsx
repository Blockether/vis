import { shortcutGlyph } from '../../lib/app-shortcuts';

/**
 * One key of a keyboard shortcut, as bold text in the page ink, as the TUI hint bar
 * writes it. The key is decorative: the control that it labels carries
 * `aria-keyshortcuts` for a screen reader.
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
  /** The key was just pressed: the key echoes it in the accent. */
  isLit?: boolean;
  /** A touch screen has no keys: the key shows only under a pointer. */
  isPointerOnly?: boolean;
  /**
   * `chip` is the small key beside a control. `text` takes the size of the text around it,
   * for a list where the key is the thing to read, such as the C-x band.
   */
  size?: 'chip' | 'text';
  className?: string;
}) {
  const ink = isLit ? 'text-accent-ink' : 'text-dialog-foreground';
  // One display utility, so Tailwind's emission order never decides between two.
  const display = isPointerOnly ? 'hidden mouse:inline' : 'inline';
  return (
    <kbd
      aria-hidden="true"
      className={`${display} shrink-0 whitespace-nowrap font-mono ${size === 'chip' ? 'text-chip' : ''} font-bold normal-case tracking-normal ${ink} ${className}`}
    >
      {shortcutGlyph(keyName)}
    </kbd>
  );
}
