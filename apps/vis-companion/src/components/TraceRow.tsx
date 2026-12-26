import { useId, type ReactNode } from 'react';
import { ArrowUpRight } from 'lucide-react';
import { ChevronIcon } from './icons';
import { Button } from './ui/button';
import { CollapsibleContent } from './ui/collapsible';

export const traceGrid = 'relative grid grid-cols-[minmax(0,1fr)_auto_1.5rem] gap-x-(--layout-sm) px-(--layout-md)';

export function TraceRow({ agentId, open, toggle, preview, isWide = false, action, onJump, children }: {
  agentId?: string;
  open: boolean;
  toggle: () => void;
  preview?: () => ReactNode;
  /** The preview reaches the end of the row, for jump controls of its own. */
  isWide?: boolean;
  action: string;
  onJump?: () => void;
  children: ReactNode;
}) {
  const body = useId();
  return (
    <>
      <Button variant="agent-row" type="button" disabled={!preview} data-agent-row={agentId}
        aria-expanded={preview ? open : undefined} aria-controls={preview ? body : undefined}
        data-disclosure-toggle={preview ? true : undefined} onClick={toggle}
        className="relative col-start-1 row-start-1 w-full min-w-0 items-center gap-x-(--layout-gap) py-(--layout-compact) enabled:hover:bg-transparent! disabled:opacity-100 grid grid-cols-[auto_minmax(0,1fr)] pl-(--layout-xl)">
        {children}
        {preview && <ChevronIcon open={open} className="size-(--vis-icon-mark) text-dialog-hint group-hover:text-accent-ink absolute left-0" />}
      </Button>
      {onJump && <TraceJump action={action} onJump={onJump} className="col-start-3 row-start-1" />}
      {preview && <div className={`col-span-full row-start-2 min-w-0 ${isWide ? 'pl-(--layout-xl)' : 'px-(--layout-xl)'}`}>
        <CollapsibleContent isInstant id={body} open={open} className="pb-(--layout-sm)">
          {preview}
        </CollapsibleContent>
      </div>}
    </>
  );
}

/** The control at the end of a row that leaves for its source. */
export function TraceJump({ action, onJump, className = '' }: { action: string; onJump: () => void; className?: string }) {
  return (
    <span className={`inline-flex items-center gap-(--layout-sm) self-center justify-self-end ${className}`}>
      <span role="separator" aria-orientation="vertical" className="h-3.5 border-l border-field-edge" />
      <Button variant="ghost" size="icon" aria-label={action} title={action}
        className="text-dialog-hint" onClick={onJump}>
        <ArrowUpRight className="size-(--vis-icon-row)" />
      </Button>
    </span>
  );
}
