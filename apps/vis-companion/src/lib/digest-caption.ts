import { receiptHeadline, searchCaptionParts, testTitle, workTitle } from './activity';
import { attachmentIsArtifact, isVisualization } from './artifacts';
import type { ActivityRow, IterationAttachment } from './wire.generated';
import type { HeldBlock } from './types';

const testNames = new Intl.ListFormat('en');

// Keep the last complete heading while the next paragraph streams in.
function summaryHeading(text: string): string {
  let heading = '';
  for (const paragraph of text.split(/\r?\n[ \t]*\r?\n/)) {
    const line = paragraph.split(/\r?\n/, 1)[0].trim();
    const match = /^(?:#{1,6}\s+)?\*\*([^*]+)\*\*$/.exec(line) ?? /^#{1,6}\s+([^*]+)$/.exec(line);
    if (match?.[1].trim()) heading = match[1].trim();
  }
  return heading;
}

/** The text through its first full stop. A list number, `v1.2` and `e.g. a` end no sentence. */
function firstSentence(text: string): string {
  const number = /^\d+[.)]\s+/.exec(text)?.[0] ?? '';
  const end = /^.*?[.!?…]+["')\]”]*(?=\s+[^\p{Ll}\s]|\s*$)/u.exec(text.slice(number.length));
  return end ? number + end[0] : text;
}

function blockSource(block: HeldBlock | undefined): string {
  return block?.code ?? block?.display_code ?? '';
}

export function commandLabel(text: string): string {
  return text.replace(/^[a-z]/, (letter) => letter.toUpperCase());
}

// A shell row without a heading has the command line as its headline. Keep arguments
// in the expanded terminal.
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
    const shell = row.presentation?.content.find((block) => block.type === 'shell');
    const command = shellStart(shell?.command[0] || row.presentation?.headline || row.summary);
    const kind = fileCommand(command);
    if (kind) return kind;
  }
  if (row.operation === 'grep') return 'search';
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

type Caption = string | { prefix: string; names: string[] };

function activityTitle(row: ActivityRow | undefined): Caption {
  if (!row) return '';
  if (row.presenter === 'shell') return shellTitle(row.presentation?.headline || row.summary);
  const headline = receiptHeadline(row)?.trim();
  const object = row.fallback?.object;
  if (!row.presentation && object) {
    const verb = headline ? headline + ' ' : '';
    if (row.operation === 'grep') {
      const { prefix, names } = searchCaptionParts(object);
      return { prefix: commandLabel(verb) + prefix, names };
    }
    if (row.operation === 'cat' || row.operation === 'ls' || row.operation === 'patch') {
      return { prefix: verb, names: [object] };
    }
  }
  const label = row.presentation && headline ? headline
    : [row.presentation ? row.fallback?.headline : headline, row.fallback?.object].filter(Boolean).join(' ');
  return row.operation === 'grep' ? commandLabel(label) : label;
}

export function digestCaption(
  thinking: string,
  rows: ActivityRow[],
  blocks: HeldBlock[],
  attachments: IterationAttachment[],
  counts?: { running: number; failed: number; cancelled: number; notRun?: number },
): Caption {
  if (thinking && !blocks.length && !rows.length && !attachments.length) {
    const first = thinking.trimStart().split(/\r?\n/, 1)[0].trim();
    const label = summaryHeading(first) || firstSentence(first) || 'Thinking';
    const comma = label.length > 64 ? label.search(/,(?!\d)/) : -1;
    return comma > 0 ? label.slice(0, comma).trimEnd() : label;
  }
  const source = blockSource(blocks.at(-1));
  const heading = summaryHeading(thinking);
  const file = attachments.filter(attachmentIsArtifact).at(-1);
  const row = rows.find((item) => item.state === 'running') ?? rows.at(-1);
  const operation = row?.operation;
  // A failed call has no attachment yet. Never put its markup in the caption.
  const attempt = !file && !row && /^\s*(?:await\s+)?(visualize|attach)\s*\(/m.exec(source)?.[1];
  if (isVisualization(file?.filename, file?.media_type) || operation === 'visualize' ||
      attempt === 'visualize' || (attempt === 'attach' && source.includes('.visualize.html'))) {
    return 'Visualization';
  }
  if (attempt === 'attach') return 'Attaching file';
  if (file || operation === 'attach') {
    return heading || (file?.filename ? `Attached ${file.filename}` : 'Attachment');
  }
  const active = rows.filter((item) => item.state === 'running');
  const current = active.length ? active : rows;
  if (row && testTitle(row)) {
    const tests = [...new Set(current.map(testTitle).filter((test): test is string => Boolean(test)))];
    return 'Testing ' + testNames.format(tests);
  }
  const edit = row?.presenter === 'patch' || operation === 'patch' ||
    (row?.signal === 'mutation' && row.presenter !== 'shell');
  let fallback = rows.length ? 'Activity' : source ? 'Code execution' : thinking ? 'Thinking' : 'Output';
  if (edit) fallback = 'Editing files';
  else if (counts?.running || counts?.failed || counts?.cancelled) {
    // A count can arrive before the first receipt. Never use raw source as a title.
    const shell = operation === 'bash' || /^\s*(?:\w+\s*=\s*)?(?:await\s+)?bash\s*\(/m.test(source);
    if (shell) fallback = 'Shell command';
    // A preview has no source yet.
    else if (counts.running) fallback = source ? 'Running code' : 'Preparing tool call';
    else fallback = counts.failed ? 'Execution failed'
      : blocks.some((block) => block.status === 'interrupted') ? 'Execution interrupted' : 'Execution cancelled';
  } else if (counts?.notRun && counts.notRun === blocks.length) fallback = 'Code not run';
  // The tools name the work. A thinking heading only fills in before the first operation.
  return (row && workTitle(row, current)) || activityTitle(row) || heading || fallback;
}
