import { useId, useState } from 'react';
import { TeamPhase } from '@/components/AgentDock';
import { Button } from '@/components/Button';
import { CollapsibleContent } from '@/components/Collapsible';
import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { StatusLines, StatusToggle, type StatusLine } from './StatusLines';

export const group = 'Transcript';

const running: StatusLine[] = [
  { id: 'model', text: 'Downloading the voice model', state: 'running', progress: 0.42 },
  { id: 'index', text: 'Building the search index', state: 'running', progress: 0.8 },
];
const unknown: StatusLine[] = [{ id: 'prepare', text: 'Preparing the microphone', state: 'running' }];

// The composer under the lines draws their lower edge.
const frame = 'w-full min-w-0 sm:border-b sm:border-field-edge';

function FailedLine() {
  const [state, setState] = useState<'failed' | 'running' | 'hidden'>('failed');
  if (state === 'hidden') return <Button variant="outline" onClick={() => setState('failed')}>Show again</Button>;
  const hide = () => setState('hidden');
  return <div className={frame}><StatusLines lines={[state === 'running'
    ? { id: 'voice', text: 'Downloading again', state, progress: 0.1, onDismiss: hide }
    : { id: 'voice', text: 'The voice model did not download', state, retry: { label: 'Retry the download', disabled: false, run: () => setState('running') }, onDismiss: hide }]} /></div>;
}

function FoldedLines() {
  const [open, setOpen] = useState(false);
  const list = useId();
  return (
    <>
      <TeamPhase phase="Vis is writing" iteration={3} controls={<StatusToggle lines={running} open={open} onOpenChange={setOpen} listId={list} />} />
      <CollapsibleContent id={list} open={open}><StatusLines lines={running} /></CollapsibleContent>
    </>
  );
}

export default function StatusLinesExample() {
  const mode = useVariants('Progress', 'Unknown', 'Failed', 'Folded');
  return (
    <Example component="StatusLines" summary="What runs or failed beside the session, as lines above the composer." variants={mode}>
      {mode.selected === 'Failed' ? <FailedLine /> : (
        <div className={frame}>
          {mode.selected === 'Folded' ? <FoldedLines /> : <StatusLines lines={mode.selected === 'Progress' ? running : unknown} />}
        </div>
      )}
    </Example>
  );
}
