import { testTitle, type ActivityRow } from './activity';
import { attachmentIsArtifact, isVisualization } from './artifacts';
import type { IterationAttachment, TranscriptForm } from './types';

const testNames = new Intl.ListFormat('en');

// With activity, only a standalone heading can replace its label. Keep the last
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

// Sessions saved before title metadata carry their label in the source.
function blockSource(form: TranscriptForm | undefined): string {
  const source = form?.code ?? form?.source ?? form?.src ?? form?.display_code;
  return typeof source === 'string' ? source : '';
}

function blockTitle(source: string): string {
  const line = source.trimStart().split(/\r?\n/, 1)[0];
  return /^(?:#|\/\/|--|;+)\s*Step:\s*(.+)$/.exec(line)?.[1].trim() ?? '';
}

export function commandLabel(text: string): string {
  return text.replace(/^[a-z]/, (letter) => letter.toUpperCase());
}

// Older shell receipts use the command line as their headline. Keep arguments
// in the expanded terminal, even when the provider supplied no heading.
function shellStart(command: string) {
  return command.trim().replace(/^cd\s+[^;&\n]+(?:&&|;)\s*/, '');
}

function fileCommand(command: string) {
  if (/^(?:(?:rg|ripgrep)\s+--files|ls|tree|find)\b/.test(command)) return 'files';
  if (/^(?:rg|ripgrep|grep|git\s+grep)\b/.test(command)) return 'search';
  return undefined;
}

export function operationIcon(row: ActivityRow | undefined) {
  if (!row) return 'terminal';
  if (row.presenter === 'shell') {
    const terminal = row.presentation?.content.find((block) => block.type === 'terminal');
    const command = shellStart(terminal?.command[0] || row.presentation?.headline || row.summary);
    const kind = fileCommand(command);
    if (kind) return kind;
  }
  if (row.operation === 'grep' || row.operation === 'search') return 'search';
  if (row.operation === 'cat' || row.operation === 'ls') return 'files';
  return 'terminal';
}

function shellTitle(command: string): string {
  const start = shellStart(command);
  const commit = /(?:^|&&|;|\n)\s*git\s+commit\b/.test(start);
  const push = /(?:^|&&|;|\n)\s*git\s+push\b/.test(start);
  if (commit && push) return 'Committing and pushing changes';
  if (commit) return 'Committing changes';
  if (push) return 'Pushing changes';
  if (/^git\s+add\b/.test(start)) return 'Staging changes';
  if (/^git\s+status\b/.test(start)) return 'Checking Git status';
  if (/^git\s+log\b/.test(start)) return 'Reading commit history';
  if (/^git\s+diff\b/.test(start)) return 'Reviewing changes';
  if (/^wc\s+-l\b/.test(start)) return 'Counting lines';
  const kind = fileCommand(start);
  if (kind === 'files') return 'Listing files';
  if (kind === 'search') return 'Searching files';
  if (/^(?:cargo test|npm test|pytest|vitest)\b/.test(start)) return 'Running tests';
  if (/^(?:cargo check|npm run typecheck)\b/.test(start)) return 'Checking types';
  if (/^(?:cargo build|npm run build)\b/.test(start)) return 'Building the project';
  if (/^(?:cat|head|tail|sed -n)\b/.test(start)) return 'Reading files';
  const program = /^([a-zA-Z][\w.-]{0,30})(?=\s|$)/.exec(start)?.[1];
  return program ? `Running ${program}` : 'Shell command';
}

function activityTitle(row: ActivityRow | undefined): string {
  if (!row) return '';
  if (row.presenter === 'shell') return shellTitle(row.presentation?.headline || row.summary);
  const fallback = row.fallback;
  const action = [fallback?.headline, fallback?.object].filter(Boolean).join(' ');
  const label = row.presentation?.headline.trim() || action;
  return row.operation === 'grep' || row.operation === 'search' ? commandLabel(label) : label;
}

export function digestCaption(
  thinking: string,
  rows: ActivityRow[],
  forms: TranscriptForm[],
  attachments: IterationAttachment[],
  counts?: { running: number; failed: number; cancelled: number },
  progress = '',
): { icon: 'image' | 'edit' | ReturnType<typeof operationIcon>; title: string } {
  if (thinking && !forms.length && !rows.length && !attachments.length) {
    const first = thinking.trimStart().split(/\r?\n/, 1)[0].trim();
    const label = summaryHeading(first) || first || 'Thinking';
    const comma = label.length > 64 ? label.search(/,(?!\d)/) : -1;
    return { icon: 'terminal', title: comma > 0 ? label.slice(0, comma).trimEnd() : label };
  }
  const source = blockSource(forms.at(-1));
  const step = forms.reduce((title, form) => form.step_title?.trim() || title, '') || blockTitle(source);
  const title = step || summaryHeading(thinking);
  const file = attachments.filter(attachmentIsArtifact).at(-1);
  const row = rows.find((item) => item.state === 'running') ?? rows.at(-1);
  const operation = row?.operation ?? forms.at(-1)?.op;
  // A failed call has no attachment yet. Never put its markup in the caption.
  const attempt = !file && !row && /^\s*(?:await\s+)?(visualize|attach)\s*\(/m.exec(source)?.[1];
  if (isVisualization(file?.filename, file?.media_type) || operation === 'visualize' ||
      attempt === 'visualize' || (attempt === 'attach' && source.includes('.visualize.html'))) {
    return { icon: 'image', title: step || 'Visualization' };
  }
  if (attempt === 'attach') return { icon: 'image', title: step || 'Attaching file' };
  if (file || operation === 'attach') {
    return { icon: 'image', title: title || (file?.filename ? `Attached ${file.filename}` : 'Attachment') };
  }
  if (!title && row && testTitle(row)) {
    const active = rows.filter((item) => item.state === 'running');
    const tests = [...new Set((active.length ? active : rows).map(testTitle).filter((test): test is string => Boolean(test)))];
    return { icon: 'terminal', title: 'Testing ' + testNames.format(tests) };
  }
  const edit = row?.presenter === 'patch' || operation === 'patch' || operation === 'edit' ||
    (row?.signal === 'mutation' && row.presenter !== 'shell');
  // Untitled code still has a public progress note in many saved turns.
  if (!title && !row && source && progress) {
    const clause = progress.trim().split(/\r?\n|[.!?](?:\s|$)|[,;:]\s|\s+\(/, 1)[0].trim();
    if (clause) return { icon: 'terminal', title: clause };
  }
  let fallback = rows.length ? 'Activity' : source ? 'Code execution' : thinking ? 'Thinking' : 'Output';
  if (edit) fallback = 'Editing files';
  else if (counts?.running || counts?.failed || counts?.cancelled) {
    // A count can arrive before the first receipt. Never use raw source as a title.
    const shell = operation === 'bash' || /^\s*(?:\w+\s*=\s*)?(?:await\s+)?bash\s*\(/m.test(source);
    if (shell) fallback = 'Shell command';
    else if (counts.running) fallback = 'Running code';
    else fallback = counts.failed ? 'Execution failed' : 'Execution cancelled';
  }
  return {
    icon: edit ? 'edit' : operationIcon(row),
    title: title || activityTitle(row) || fallback,
  };
}
