import { cva } from 'class-variance-authority';
import { pickerFrame } from './classes';

export const toggleGroupVariants = cva('flex max-w-full', {
  variants: {
    variant: {
      spaced: 'flex-wrap gap-(--layout-compact)',
      plain: '',
      picker: [pickerFrame, 'gap-(--layout-pixel) overflow-hidden bg-field-edge'],
      default: 'flex-wrap pl-(--layout-pixel) min-w-0 [&>*]:max-w-full',
      segments: 'flex-wrap pl-(--layout-pixel) pt-(--layout-pixel)',
    },
  },
});

export const toggleGroupItemVariants = cva(
  'relative items-center justify-center face-app focus-visible:z-[2] focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-(--vis-disabled-choice-opacity)',
  {
    variants: {
      variant: {
        picker: 'inline-flex h-full flex-1 type-picker-value px-(--layout-segment-inset)',
        default: '-ml-(--layout-pixel) border type-control-detail inline-flex h-(--layout-control-height) min-w-0 px-(--layout-control) focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-accent-edge mouse:h-(--layout-control-height)',
        segments: '-ml-(--layout-pixel) border type-control-detail -mt-(--layout-pixel) flex min-h-(--layout-choice-height) min-w-16 px-(--layout-md) transition-colors focus-visible:border-accent-edge focus-visible:ring-(length:--vis-focus-thin-width) focus-visible:ring-accent-edge motion-reduce:transition-none mouse:min-h-(--layout-choice-height)',
      },
      pressed: {
        true: 'z-[1] bg-accent text-accent-foreground',
        false: 'bg-input text-white enabled:hover:text-accent-ink',
      },
    },
    compoundVariants: [
      { variant: 'picker', pressed: true, className: 'emphasis-strong' },
      { variant: 'picker', pressed: false, className: 'emphasis-regular' },
      { variant: ['default', 'segments'], pressed: true, className: 'border-accent' },
      { variant: ['default', 'segments'], pressed: false, className: 'border-field-edge' },
      { variant: 'segments', pressed: false, className: 'enabled:active:bg-hover' },
    ],
  },
);
