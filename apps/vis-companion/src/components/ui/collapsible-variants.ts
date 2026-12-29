import { cva } from 'class-variance-authority';
import { BAND_NAME, THINKING_LABEL } from './classes';

// Disclosure keeps its tone names as variants. Default stays default, compact uses sm,
// and comfortable uses lg.
export const collapsibleTriggerVariants = cva(
  'flex min-w-0 select-none items-center text-left face-app transition-colors focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-accent-edge motion-reduce:transition-none',
  {
    variants: {
      variant: {
        step: [BAND_NAME, 'text-white enabled:hover:text-accent-ink'],
        thinking: [THINKING_LABEL, 'enabled:hover:text-accent-ink'],
        muted: 'text-footer-muted enabled:hover:text-accent-ink',
        caption: 'w-auto casing-heading spacing-group text-dialog-hint enabled:hover:text-accent-ink',
        branch: 'emphasis-strong text-white enabled:hover:text-accent-ink',
        chronology: 'text-code-result enabled:hover:text-accent-ink',
        execution: 'text-code-result enabled:hover:text-accent-ink',
      },
      size: {
        default: '',
        sm: 'relative min-h-(--layout-small-action) type-compact-control after:absolute after:inset-x-0 after:-inset-y-2.5 after:-z-10 after:content-[""] mouse:after:-inset-y-0.5',
        lg: 'min-h-(--layout-choice-height) type-control-detail mouse:min-h-(--layout-choice-height)',
      },
      bleed: { true: '-ml-(--layout-sm) px-(--layout-sm)', false: '' },
      alignsWithMarks: { true: 'gap-(--layout-gap)', false: 'gap-(--layout-compact)' },
    },
    compoundVariants: [
      { size: 'default', variant: ['step', 'branch', 'thinking'], className: 'min-h-(--layout-disclosure) mouse:min-h-(--layout-disclosure) type-control-detail' },
      { size: 'default', variant: ['muted', 'caption', 'chronology'], className: 'min-h-(--layout-disclosure) mouse:min-h-(--layout-disclosure) type-control-badge' },
      { size: 'default', variant: 'execution', className: 'relative min-h-(--layout-inline-height) type-control-detail mouse:min-h-(--layout-inline-height) after:absolute after:inset-x-0 after:-inset-y-2.5 after:-z-10 after:content-[""] mouse:after:inset-y-0' },
      { bleed: true, variant: ['step', 'thinking', 'muted', 'branch', 'chronology', 'execution'], className: 'w-[calc(100%_+_0.5rem)]' },
      { bleed: false, variant: ['step', 'thinking', 'muted', 'branch', 'chronology', 'execution'], className: 'w-full' },
    ],
    defaultVariants: { variant: 'muted', size: 'default', bleed: false, alignsWithMarks: false },
  },
);
