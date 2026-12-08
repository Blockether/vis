import { cva } from 'class-variance-authority';

export const textareaVariants = cva('', {
  variants: {
    size: {
      // The comment editor sets the initial height with its row count.
      'comment-draft': 'min-h-0 px-2.5 py-1 text-ui transition-none disabled:text-muted',
      // Keep the prompt inline and use the same text size on touch and pointer.
      prompt: 'inline-block min-h-32 p-3 text-body transition-none disabled:text-muted mouse:text-body',
    },
  },
});
