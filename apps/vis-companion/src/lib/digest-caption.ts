import type { ActivityRow } from './activity';
import { attachmentIsArtifact } from './artifacts';
import type { IterationAttachment, TranscriptForm } from './types';

// Only a standalone heading can leave the folded summary. Keep the last
// complete heading while the next paragraph streams in.
function summaryHeading(text: string): string {
  let heading = '';
  for (const paragraph of text.split(/\r?\n[ \t]*\r?\n/)) {
    const line = paragraph.split(/\r?\n/, 1)[0].trim();
    const match = /^(?:#{1,6}\s+)?\*\*([^*]+)\*\*$/.exec(line) ?? /^#{1,6}\s+([^*]+)$/.exec(line);
    if (match?.[1].trim()) heading = match[1].trim();
  }
  return heading;
}

function activityTitle(row: ActivityRow | undefined): string {
  if (!row) return '';
  const fallback = row.fallback;
  const action = [fallback?.headline, fallback?.object].filter(Boolean).join(' ');
  return row.presentation?.headline.trim() || action || (row.presenter === 'shell' ? row.summary : '');
}

export function digestCaption(
  thinking: string,
  rows: ActivityRow[],
  forms: TranscriptForm[],
  attachments: IterationAttachment[],
) {
  const title = summaryHeading(thinking);
  const file = attachments.filter(attachmentIsArtifact).at(-1);
  const row = rows.find((item) => item.state === 'running') ?? rows.at(-1);
  const operation = row?.operation ?? forms.at(-1)?.op;
  if (file || operation === 'attach') {
    return { icon: 'image', title: title || (file?.filename ? `Attached ${file.filename}` : 'Attachment') };
  }
  const edit = row?.presenter === 'patch' || operation === 'patch' || operation === 'edit' ||
    (row?.signal === 'mutation' && row.presenter !== 'shell');
  return {
    icon: edit ? 'edit' : 'terminal',
    title: title || activityTitle(row) || (edit ? 'Editing files' : ''),
  };
}
