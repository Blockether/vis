import { clsx, type ClassValue } from 'clsx';
import { extendTailwindMerge } from 'tailwind-merge';

// The text steps and the one shadow of `index.css` are not the Tailwind defaults.
// Without them, `text-ui` reads as a colour and `cn('text-ui', 'text-white')`
// drops the size.
const merge = extendTailwindMerge({
  extend: {
    theme: {
      text: ['chip', 'meta', 'ui', 'body', 'title', 'subhead', 'head', 'display'],
      shadow: ['float'],
    },
  },
});

/** Join class names. When two classes set the same property, the last one stays. */
export function cn(...inputs: ClassValue[]): string {
  return merge(clsx(inputs));
}
