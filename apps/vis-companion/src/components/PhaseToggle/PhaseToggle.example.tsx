import { useId, useState, type ReactNode } from 'react';
import { TeamPhase } from '@/components/AgentDock/AgentDock';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { CircleXIcon, ListIcon } from '@/components/Icons/Icons';
import { Example, Row } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { PhaseToggle } from './PhaseToggle';

export const group = 'Transcript';

function PhaseLine({ phase, label, icon, lines, initial = false }: {
  phase: string; label: string; icon: ReactNode; lines: readonly string[]; initial?: boolean;
}) {
  const [open, setOpen] = useState(initial);
  const list = useId();
  return (
    <div className="w-full min-w-0 sm:border-b sm:border-field-edge">
      <TeamPhase phase={phase} iteration={4} controls={
        <PhaseToggle label={label} open={open} onOpenChange={setOpen} listId={list}>{icon}</PhaseToggle>
      } />
      <CollapsibleContent id={list} open={open}>
        <ul className="border-b border-edge edge-inner py-(--layout-sm) type-ui text-dialog-hint sm:border sm:border-b-0 sm:border-field-edge">
          {lines.map((line) => <li key={line}>{line}</li>)}
        </ul>
      </CollapsibleContent>
    </div>
  );
}

export default function PhaseToggleExample() {
  return (
    <Example component="PhaseToggle" summary="An icon in the running line. It opens the list under the line.">
      <Row label="queue">
        <PhaseLine phase="Vis is thinking" label="Queued, 2" icon={<ListIcon className={iconSize.row} />} lines={['Add a test for it', 'Then write the changelog']} />
      </Row>
      <Row label="failure">
        <PhaseLine initial phase="Vis is writing" label="Download failed" icon={<CircleXIcon className={`${iconSize.row} text-err-ink`} />} lines={['The voice model did not download.']} />
      </Row>
    </Example>
  );
}
