import { cva } from 'class-variance-authority';
import { iconControlClass } from './classes';

// CopyChip: edge uses the edge variant. Default size stays default and compact uses sm.
export const copyEdgeClass = [
  iconControlClass,
  'grid h-auto w-8 shrink-0 self-stretch items-center justify-items-end bg-transparent text-dialog-hint transition-colors duration-150 enabled:hover:text-white [&>svg]:mr-(--layout-gutter) -mr-(--layout-gutter) after:absolute after:top-0 after:bottom-0 after:left-0 after:-right-3 after:content-[""] motion-reduce:transition-none sm:w-9 sm:after:-right-2 mouse:h-auto mouse:w-7 mouse:after:content-none',
];

export const copyValueVariants = cva(
  'relative inline-flex h-(--layout-control-height) items-center justify-center gap-(--layout-xs) border px-(--layout-sm) text-center face-app type-compact-control transition-colors duration-150 after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent-edge motion-reduce:transition-none mouse:h-(--layout-control-height) mouse:after:content-none',
  {
    variants: {
      size: {
        default: 'min-w-[6ch] bg-button text-button-foreground',
        sm: 'min-w-11 border-transparent bg-transparent mouse:min-w-7 sm:min-w-[6ch]',
      },
      status: { idle: '', copying: '', copied: '', error: '' },
    },
    compoundVariants: [
      { size: 'default', status: ['idle', 'copying'], className: 'border-field-edge' },
      { size: 'default', status: 'copied', className: 'border-ok' },
      { size: 'default', status: 'error', className: 'border-err' },
      { size: 'sm', status: ['idle', 'copying', 'error'], className: 'text-white enabled:hover:text-accent-ink' },
      { size: 'sm', status: 'copied', className: 'text-ok' },
    ],
  },
);
