import { useId, type ReactNode } from 'react';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/Collapsible/Collapsible';

export function ViewCollapsible({ label, description, icon, isOpen, onToggle, children }: {
  label: ReactNode; description?: string; icon?: ReactNode; isOpen: boolean;
  onToggle: () => void; children: ReactNode;
}) {
  const id = useId();
  return (
    <div className="min-w-0 rounded-none border border-edge-strong">
      <CollapsibleTrigger aria-controls={id} open={isOpen} inlineChevron variant="branch" size="lg" className="justify-between px-(--layout-lg) py-(--layout-md) [&>svg:last-child]:mt-(--layout-hairline) [&>svg:last-child]:self-start" onClick={onToggle}>
        <span className="min-w-0">
          <span className="flex items-center gap-(--layout-gap)">{icon}{label}</span>
          {description && <span className="block type-detail emphasis-regular text-dialog-hint">{description}</span>}
        </span>
      </CollapsibleTrigger>
      <CollapsibleContent id={id} open={isOpen} className="border-t border-edge-strong px-(--layout-lg) py-(--layout-md)">{children}</CollapsibleContent>
    </div>
  );
}
