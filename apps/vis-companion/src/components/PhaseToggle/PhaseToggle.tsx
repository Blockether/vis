import type { ReactNode } from 'react';
import { CollapsibleTrigger } from '@/components/Collapsible/Collapsible';

/** An icon in the running line that opens a list under it. The label has the name and the numbers. */
export function PhaseToggle({ label, title = label, open, onOpenChange, listId, children }: {
  label: string;
  title?: string;
  open: boolean;
  onOpenChange: (open: boolean) => void;
  listId: string;
  children: ReactNode;
}) {
  return (
    // The control keeps the height of the line and reaches past it for a finger.
    <CollapsibleTrigger variant="chronology" size="lg" hidesChevron open={open} onOpenChange={onOpenChange}
      aria-label={label} aria-controls={listId} title={title}
      className="relative z-10 vertical-target w-auto min-h-0 mouse:min-h-0 shrink-0 text-accent-ink rhythm-trace after:-inset-x-(--layout-sm)">
      {children}
    </CollapsibleTrigger>
  );
}
