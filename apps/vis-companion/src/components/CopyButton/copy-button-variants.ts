import { iconControlClass } from '@/lib/ui/classes';

// Reach into the gutter without moving the icon.
export const copyEdgeClass = [
  iconControlClass,
  'grid h-auto w-8 shrink-0 self-stretch items-center justify-items-end bg-transparent text-dialog-hint transition-colors enabled:hover:text-white [&>svg]:mr-(--layout-gutter) -mr-(--layout-gutter) after:absolute after:top-0 after:bottom-0 after:left-0 after:-right-3 after:content-[""] motion-reduce:transition-none sm:w-9 sm:after:-right-2 mouse:h-auto mouse:w-7 mouse:after:content-none',
];
