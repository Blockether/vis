import { useId, type ReactNode } from 'react';
import { ArrowUpRight } from 'lucide-react';
import { ChevronIcon } from './icons';
import { Button } from './ui/button';
import { CollapsibleContent } from './ui/collapsible';

export const traceGrid = 'relative grid grid-cols-[minmax(0,1fr)_auto_1.5rem] gap-x-(--layout-sm) px-(--layout-md)';

export function TraceRow({ trailingChevron = false, isPlain = false, agentId, open, toggle, preview, action, onJump, children }: {
  trailingChevron?: boolean;
  /** No rule before the jump control, and one column for what stands before the chevron. */
  isPlain?: boolean;
  agentId?: string;
  open: boolean;
  toggle: () => void;
  preview?: () => ReactNode;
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
        className={`relative col-start-1 row-start-1 w-full min-w-0 items-center gap-x-(--layout-gap) py-(--layout-compact) enabled:hover:bg-transparent! disabled:opacity-100 ${trailingChevron ? 'flex' : 'grid grid-cols-[auto_minmax(0,1fr)] pl-(--layout-xl)'}`}>
        {children}
        {preview && <ChevronIcon open={open} className={`size-(--vis-icon-mark) text-dialog-hint group-hover:text-accent-ink ${trailingChevron ? '' : 'absolute left-0'}`} />}
        {!preview && isPlain && <span className="size-(--vis-icon-mark) shrink-0" />}
      </Button>
      {onJump && (
        <span className="col-start-3 row-start-1 inline-flex items-center gap-(--layout-sm) self-center justify-self-end">
          {!isPlain && <span role="separator" aria-orientation="vertical" className="h-3.5 border-l border-field-edge" />}
          <Button variant="ghost" size="icon" aria-label={action} title={action}
            className="text-dialog-hint" onClick={onJump}>
            <ArrowUpRight className="size-(--vis-icon-row)" />
          </Button>
        </span>
      )}
      {preview && <div className="col-span-full row-start-2 min-w-0 px-(--layout-xl)">
        <CollapsibleContent isInstant id={body} open={open} className="pb-(--layout-sm)">
          {preview}
        </CollapsibleContent>
      </div>}
    </>
  );
}
