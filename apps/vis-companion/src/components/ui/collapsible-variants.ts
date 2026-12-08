import { cva } from 'class-variance-authority';
import { BAND_NAME } from './classes';

// Disclosure keeps its tone names as variants. Default stays default, compact uses sm,
// and comfortable uses lg.
export const collapsibleTriggerVariants = cva(
  'flex min-w-0 cursor-pointer select-none items-center text-left font-mono transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none',
  {
    variants: {
      variant: {
        step: [BAND_NAME, 'text-white enabled:hover:text-accent-ink'],
        thinking: 'font-bold italic tracking-[0.07em] text-thinking enabled:hover:text-dialog-hint-key',
        muted: 'text-footer-muted enabled:hover:text-accent-ink',
        caption: 'w-auto uppercase tracking-[0.08em] text-dialog-hint enabled:hover:text-accent-ink',
        branch: 'font-bold text-white enabled:hover:text-accent-ink',
        chronology: 'text-code-result enabled:hover:text-accent-ink',
        execution: 'text-code-result enabled:hover:text-accent-ink',
      },
      size: {
        default: '',
        sm: 'relative min-h-6 text-ui mouse:text-meta after:absolute after:inset-x-0 after:-inset-y-2.5 after:-z-10 after:content-[""] mouse:after:-inset-y-0.5',
        lg: 'min-h-11 text-ui mouse:min-h-7',
      },
      bleed: { true: '-ml-2 px-2', false: '' },
      alignsWithMarks: { true: 'gap-2', false: 'gap-1.5' },
    },
    compoundVariants: [
      { size: 'default', variant: ['step', 'branch', 'thinking'], className: 'min-h-8 mouse:min-h-6 text-ui' },
      { size: 'default', variant: ['muted', 'caption', 'chronology'], className: 'min-h-8 mouse:min-h-6 text-chip' },
      { size: 'default', variant: 'execution', className: 'relative min-h-9 text-ui mouse:min-h-7 after:absolute after:inset-x-0 after:-inset-y-1 after:-z-10 after:content-[""] mouse:after:inset-y-0' },
      { bleed: true, variant: ['step', 'thinking', 'muted', 'branch', 'chronology', 'execution'], className: 'w-[calc(100%_+_0.5rem)]' },
      { bleed: false, variant: ['step', 'thinking', 'muted', 'branch', 'chronology', 'execution'], className: 'w-full' },
    ],
    defaultVariants: { variant: 'muted', size: 'default', bleed: false, alignsWithMarks: false },
  },
);
