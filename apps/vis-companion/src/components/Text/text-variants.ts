import { cva, type VariantProps } from 'class-variance-authority';
import { BAND_NAME } from '@/lib/ui/classes';

const readingText = 'casing-original spacing-default';

// Text roles keep their names. BandLabel becomes band-label. BandTally becomes tally.
// The old default, inherit and hint tones keep their names as ink. The err tone becomes error.
// Headings and rows keep their type size with touch and pointer controls.
// Larger touch type caused provider names to clip. Tallies use smaller type with a pointer.
export const textVariants = cva('face-app', {
  variants: {
    variant: {
      page: [readingText, 'type-head emphasis-heading'],
      band: [readingText, 'type-subhead emphasis-heading'],
      group: [readingText, 'type-group emphasis-strong casing-heading spacing-band'],
      heading: [readingText, 'type-heading emphasis-heading'],
      section: [readingText, 'type-section emphasis-heading'],
      label: [readingText, 'emphasis-label'],
      option: [readingText, 'emphasis-regular'],
      description: [readingText, 'emphasis-regular'],
      meta: [readingText, 'emphasis-regular'],
      'setting-value': [readingText, 'type-setting-value'],
      'band-label': ['select-none truncate type-group', BAND_NAME],
      tally: 'emphasis-regular spacing-default type-tally figures-table',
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
    { variant: ['label', 'option'], size: 'default', className: 'type-label' },
    { variant: ['label', 'option'], size: 'compact', className: 'type-label-compact' },
    { variant: ['description', 'meta'], size: 'default', className: 'type-description' },
    { variant: ['description', 'meta'], size: 'compact', className: 'type-description-compact' },
    { variant: ['group', 'description', 'meta', 'tally'], ink: 'default', className: 'text-dialog-hint' },
    { variant: ['page', 'band', 'heading', 'section', 'label', 'option', 'band-label'], ink: 'default', className: 'text-white' },
  ],
  defaultVariants: { size: 'default', ink: 'default' },
});

export type TextVariants = VariantProps<typeof textVariants>;
