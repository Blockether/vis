import { Slot } from '@radix-ui/react-slot';
import { forwardRef, useContext, type ElementType, type HTMLAttributes, type RefAttributes } from 'react';
import { cn } from '@/lib/utils';
import { CompactText } from './text-context';
import { textVariants, type TextVariants } from './text-variants';

type TextProps = HTMLAttributes<HTMLElement> & Omit<TextVariants, 'variant'> & {
  variant: NonNullable<TextVariants['variant']>;
  asChild?: boolean;
  /** Use a native tag when the children are text or multiple nodes. */
  as?: 'span' | 'p' | 'h3' | 'h4' | 'h5' | 'h6';
};

export const Text = forwardRef<HTMLElement, TextProps>(function Text(
  { as: Tag = 'span', asChild, variant, size, ink, className, ...props },
  ref,
) {
  const isCompact = useContext(CompactText);
  const Component = (asChild ? Slot : Tag) as ElementType<HTMLAttributes<HTMLElement> & RefAttributes<HTMLElement>>;
  const classes = textVariants({
    variant,
    size: size ?? (isCompact ? 'compact' : 'default'),
    ink,
    // Keep both classes when a caller adds a color. CSS order sets precedence.
    className: cn(className),
  });
  return <Component {...props} ref={ref} data-slot="text" className={classes} />;
});
Text.displayName = 'Text';

/** The shared leading inset for dialog bands and navigator rows. */
export const LIST_EDGE = 'pl-(--layout-gutter)';

/**
 * Reasoning, answers, speech and requests share this native fallback. Native
 * justification aligns it, and hyphenation fits narrow screens. No `text-pretty`: WebKit
 * then ends lines early, and their gaps get too wide to justify.
 * `JustifiedProse` aligns a line to the left when its word gaps would be too wide.
 */
export const PROSE = 'hyphens-auto [hyphenate-limit-chars:6_3_3] text-justify';
