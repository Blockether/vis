import { clsx, type ClassValue } from 'clsx';
import { extendTailwindMerge } from 'tailwind-merge';

// Keep overrides within the same typographic property. A later colour
// must never displace a size, weight or face.
const merge = extendTailwindMerge({
  extend: {
    classGroups: {
      'font-size': [{ type: [() => true] }],
      'font-family': [{ face: [() => true] }],
      'font-weight': [{ emphasis: [() => true] }],
      'font-style': ['slant-aside', 'slant-upright'],
      'text-transform': ['casing-heading', 'casing-original'],
      tracking: [{ spacing: [() => true] }],
      leading: [{ rhythm: [() => true] }],
      // The edge utilities of `layout.css` set the padding they stand for.
      px: ['edge-inner'],
      pl: ['edge-start'],
      pr: ['edge-end'],
    },
    theme: {
      shadow: ['float', 'crop', 'file-bar', 'selected-edge', 'focus-inset'],
    },
  },
});

/** Join class names. When two classes set the same property, the last one stays. */
export function cn(...inputs: ClassValue[]): string {
  return merge(clsx(inputs));
}
