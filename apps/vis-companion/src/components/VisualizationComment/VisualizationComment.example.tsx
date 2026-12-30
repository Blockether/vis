import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import type { VisualPick } from '@/lib/visualization-selection';
import { VisualizationComment } from './VisualizationComment';

export const group = 'Canvas';

const page = '<!doctype html><meta name="color-scheme" content="light dark">' +
  '<h3>Release checklist</h3><p>Two of three steps are done.</p>';
/** The place of the title in the frame. */
const box = { left: 8, top: 16, bottom: 48 };
const title: VisualPick = { variant: 0, label: 'Release checklist', path: 'body > h3', comment: '' };
const text: VisualPick = { variant: 0, label: 'Two of three steps are done.', path: 'body > p', comment: '' };

export default function VisualizationCommentExample() {
  const [frame, setFrame] = useState<HTMLIFrameElement | null>(null);
  const [members, setMembers] = useState<VisualPick[]>([]);
  const [comment, setComment] = useState('');
  const open = (picks: VisualPick[]) => setMembers(picks.map(pick => ({ ...pick, comment })));
  return (
    <Example component="VisualizationComment" summary="A comment on one or more parts of a visualization.">
      <iframe ref={setFrame} title="Preview" sandbox="" srcDoc={page} className="h-32 w-full border border-edge" />
      <Button variant="outline" aria-haspopup="dialog" onClick={() => open([title])}>Comment on the title</Button>
      <Button variant="outline" aria-haspopup="dialog" onClick={() => open([title, text])}>Comment on two parts</Button>
      <span role="status" className="type-ui text-dialog-hint">{comment ? 'Saved: ' + comment : 'No comment yet'}</span>
      {frame && members.length > 0 && (
        <VisualizationComment pick={members[0]} members={members} frame={frame} box={box} change={setComment}
          unselect={path => setMembers(members.filter(item => item.path !== path))} close={() => setMembers([])} />
      )}
    </Example>
  );
}
