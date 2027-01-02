import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import type { ActivityDiffLine } from '@/lib/wire.generated';
import { ActivityDiff } from './ActivityDiff';

export const group = 'Transcript';

const edited: ActivityDiffLine[] = [
  { kind: 'header', text: 'src/session/title.ts' },
  { kind: 'hunk', text: '@@ -12,4 +12,5 @@' },
  { kind: 'context', text: 'export function sessionTitle(row: Session) {' },
  { kind: 'deletion', text: "  return row.title ?? 'Untitled';" },
  { kind: 'addition', text: '  const title = row.title?.trim();' },
  { kind: 'addition', text: "  return title || 'Untitled';" },
  { kind: 'context', text: '}' },
];

const long: ActivityDiffLine[] = [
  { kind: 'hunk', text: '@@ -3,1 +3,1 @@' },
  { kind: 'deletion', text: 'timeout = 30' },
  { kind: 'addition', text: 'timeout = 60  # The first build of the day reads all packages again, so it needs more time than the next builds of the same day.' },
];

const diffOf = (lines: ActivityDiffLine[]) => {
  const count = (kind: ActivityDiffLine['kind']) => lines.filter((line) => line.kind === kind).length;
  return {
    kind: 'diff' as const, lines, text: lines.map((line) => line.text).join('\n'),
    additions: count('addition'), deletions: count('deletion'), modifications: 0, is_truncated: false, is_redacted: false,
  };
};

export default function ActivityDiffExample() {
  const mode = useVariants('Edited file', 'Long line');
  return (
    <Example component="ActivityDiff" summary="The patch that a step left. A long line scrolls to the side." variants={mode}>
      <div className="w-full min-w-0"><ActivityDiff diff={diffOf(mode.selected === 'Edited file' ? edited : long)} /></div>
    </Example>
  );
}
