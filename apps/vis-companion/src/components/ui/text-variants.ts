import { cva, type VariantProps } from 'class-variance-authority';
import { BAND_NAME } from './classes';

const readingText = 'normal-case tracking-normal';

// Text roles keep their names. BandLabel becomes band-label. BandTally becomes tally.
// The old default, inherit and hint tones keep their names as ink. The err tone becomes error.
// Headings and rows keep their type size with touch and pointer controls.
// Larger touch type caused provider names to clip. Tallies use smaller type with a pointer.
export const textVariants = cva('font-mono', {
  variants: {
    variant: {
      page: [readingText, 'text-head font-semibold'],
      band: [readingText, 'text-subhead font-semibold'],
      group: [readingText, 'text-ui font-bold uppercase tracking-[0.06em]'],
      heading: [readingText, 'text-title font-semibold'],
      section: [readingText, 'text-body font-semibold'],
      label: [readingText, 'font-medium'],
      option: [readingText, 'font-normal'],
      description: [readingText, 'font-normal'],
      meta: [readingText, 'font-normal'],
      'band-label': ['select-none truncate text-ui', BAND_NAME],
      tally: 'font-normal tracking-normal text-ui tabular-nums mouse:text-meta',
    },
    size: { default: null, compact: null },
    ink: {
      default: null,
      inherit: 'text-inherit',
      error: 'text-err',
      hint: 'text-dialog-hint',
    },
  },
  compoundVariants: [
    { variant: ['label', 'option'], size: 'default', className: 'text-body' },
    { variant: ['label', 'option'], size: 'compact', className: 'text-ui' },
    { variant: ['description', 'meta'], size: 'default', className: 'text-ui' },
    { variant: ['description', 'meta'], size: 'compact', className: 'text-meta' },
    { variant: ['group', 'description', 'meta', 'tally'], ink: 'default', className: 'text-dialog-hint' },
    { variant: ['page', 'band', 'heading', 'section', 'label', 'option', 'band-label'], ink: 'default', className: 'text-white' },
  ],
  defaultVariants: { size: 'default', ink: 'default' },
});

export type TextVariants = VariantProps<typeof textVariants>;
