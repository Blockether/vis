import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type HTMLAttributes } from 'react';

import { shortcutGlyph } from '@/lib/app-shortcuts';
import { cn } from '@/lib/utils';
import { kbdVariants } from './kbd-variants';

type KbdProps = HTMLAttributes<HTMLElement> & VariantProps<typeof kbdVariants> & {
  /** The key from KeyboardEvent.key, such as ArrowUp, Enter, or q. */
  keyName: string;
};

/** The control with the shortcut carries aria-keyshortcuts. The visible key is decorative. */
export const Kbd = forwardRef<HTMLElement, KbdProps>(function Kbd(
  { keyName, lit = false, pointerOnly, size, className, ...props },
  ref,
) {
  return (
    <kbd
      ref={ref}
      data-slot="kbd"
      data-lit={lit ? '' : undefined}
      aria-hidden="true"
      className={cn(kbdVariants({ size, lit, pointerOnly }), className)}
      {...props}
    >
      {shortcutGlyph(keyName)}
    </kbd>
  );
});
Kbd.displayName = 'Kbd';
