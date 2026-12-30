import type { ComponentProps } from 'react';
import { Dialog } from '@/components/Dialog/Dialog';

const placement = {
  left: ['items-stretch justify-start sm:items-stretch', 'h-full max-w-[min(32rem,90%)] sm:max-w-[min(32rem,90%)]'],
  right: ['items-stretch justify-end sm:items-stretch', 'h-full max-w-[min(32rem,90%)] sm:max-w-[min(32rem,90%)]'],
  bottom: ['items-end justify-center sm:items-end', 'max-h-[85%] sm:max-w-none'],
} as const;

export type SheetSide = keyof typeof placement;

export function Sheet({ side, ...props }: Pick<ComponentProps<typeof Dialog>, 'children' | 'onOpenChange'> & { side: SheetSide }) {
  const [layer, pane] = placement[side];
  return <Dialog {...props} variant="fit" data-side={side} className={`bg-sheet-scrim sm:p-0 ${layer}`} paneClassName={pane} />;
}
