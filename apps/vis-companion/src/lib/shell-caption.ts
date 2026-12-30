import type { ActivityRow } from './wire.generated';

const gitCommands = {
  'log': 'Reading commit history',
  'show': 'Inspecting a revision',
  'status': 'Checking Git status',
  'diff': 'Reviewing changes',
  'add': 'Staging changes',
  'commit': 'Committing changes',
  'push': 'Pushing changes',
  'fetch': 'Fetching remote changes',
  'pull': 'Pulling changes',
  'grep': 'Searching tracked files',
  'branch': 'Checking branches',
  'rev-parse': 'Resolving a revision',
  'rev-list': 'Listing commits',
  'ls-files': 'Listing tracked files',
  'ls-tree': 'Listing revision files',
  'merge-base': 'Finding the common ancestor',
  'merge': 'Merging changes',
  'rebase': 'Rebasing changes',
  'stash': 'Managing stashed changes',
  'restore': 'Restoring files',
  'reset': 'Resetting changes',
  'switch': 'Switching branches',
  'checkout': 'Checking out a revision',
  'tag': 'Managing tags',
  'reflog': 'Reading reference history',
  'config': 'Git configuration',
  'archive': 'Creating an archive',
  'rm': 'Removing tracked files',
  'mv': 'Moving tracked files',
  'apply': 'Applying a patch',
  'check-ignore': 'Checking ignored files',
  'range-diff': 'Comparing commit ranges',
  'read-tree': 'Reading a Git tree',
  'update-index': 'Updating the Git index',
  'blame': 'Checking line history',
  'clone': 'Cloning a repository',
  'cherry-pick': 'Applying commits',
  'revert': 'Reverting changes',
  'worktree': 'Managing worktrees',
};
const gitTitles = {
  ...gitCommands,
  changed: 'Checking changed files',
  check: 'Checking the diff',
  staged: 'Reviewing staged changes',
  stat: 'Reviewing change statistics',
  names: 'Listing changed files',
  amend: 'Amending a commit',
  checkCommit: 'Checking a commit',
  checkPush: 'Checking a push',
  commitPush: 'Committing and pushing changes',
  unknown: 'Git',
};
type GitAction = keyof typeof gitTitles;
type GitFile = { file: string };
type GitCaption = { title: string; file?: string };

// Read simple commands only. Quoted commit messages, comments and heredoc
// bodies cannot introduce another action. Never expand shell expressions.
function* commands(text: string) {
  let words: string[] = [];
  let word = '';
  let quote = '';
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (c === '\\' && quote !== "'") {
      const next = text[++i];
      if (next && next !== '\n') word += next;
    } else if (quote) {
      if (c === quote) quote = '';
      else word += c;
    } else if (c === '"' || c === "'") {
      quote = c;
    } else if ((c === '#' && !word) || c === '`' || c === '(' || (c === '<' && text[i + 1] === '<')) {
      break;
    } else if (/\s|[;&|]/.test(c)) {
      if (word) words.push(word);
      word = '';
      if (c === '|' || (c === '&' && text[i + 1] !== '&')) break;
      if (c === ';' || c === '&' || c === '\n') {
        if (words.length) yield words;
        words = [];
        if (c === '&') i++;
      }
    } else {
      word += c;
    }
  }
  if (word && !quote) words.push(word);
  if (words.length) yield words;
}

function gitOperation(words: string[]): GitAction | GitFile | 'setup' | undefined {
  let i = 0;
  while (/^(?:env|command|exec|[A-Za-z_]\w*=.*)$/.test(words[i])) i++;
  if (i === words.length || ['cd', 'set', 'export'].includes(words[i])) return 'setup';
  if (!/(?:^|[/\\])git(?:\.exe)?$/.test(words[i++])) return;
  while (words[i]?.startsWith('-')) {
    if (['-C', '-c', '--git-dir', '--work-tree', '--config-env', '--namespace'].includes(words[i])) i++;
    i++;
  }
  const op = words[i++];
  const flags = new Set<string>();
  while (words[i]?.startsWith('-') && words[i] !== '--') flags.add(words[i++]);
  // A revision and a file at that revision are different requests.
  if (op === 'show') {
    const file = /^[^:]*:(.+)$/.exec(words[i])?.[1];
    if (file && !file.endsWith('/') && !file.startsWith('/')) return { file };
  }
  if (op === 'status' && [...flags].some(flag => /^(-[bs]*s[bs]*|--short|--porcelain(=v?\d+)?)$/.test(flag))) {
    return 'changed';
  }
  if (op === 'diff') {
    if (flags.has('--check')) return 'check';
    if (flags.has('--staged') || flags.has('--cached')) return 'staged';
    if (flags.has('--stat') || flags.has('--shortstat')) return 'stat';
    if (flags.has('--name-only') || flags.has('--name-status')) return 'names';
  }
  if (op === 'commit') {
    if (flags.has('--dry-run')) return 'checkCommit';
    if (flags.has('--amend')) return 'amend';
  }
  if (op === 'push' && (flags.has('--dry-run') || flags.has('-n'))) return 'checkPush';
  return Object.hasOwn(gitCommands, op) ? op as keyof typeof gitCommands : 'unknown';
}

export function gitActivity(command: string): GitCaption | undefined {
  if (command === 'git') return { title: gitTitles.unknown };
  if (!command.includes('git')) return;
  let action: GitAction | GitFile | undefined;
  for (const words of commands(command)) {
    const next = gitOperation(words);
    if (next === 'setup') continue;
    if (!next) {
      if (action && ['echo', 'printf'].includes(words[0])) continue;
      break;
    }
    if (next === 'push') {
      action = action === 'commit' || action === 'amend' ? 'commitPush' : 'push';
      break;
    }
    if (!action || next === 'commit' || next === 'amend') action = next;
  }
  if (typeof action === 'object') return { title: 'Reading a file from Git', file: action.file };
  return action && { title: gitTitles[action] };
}

function fileCommand(command: string) {
  if (/^(?:(?:rg|ripgrep)\s+--files|ls|tree|find)\b/.test(command)) return 'files';
  if (/^(?:rg|ripgrep|grep)\b/.test(command)) return 'search';
  return 'terminal';
}

function shellTitle(start: string, icon: 'files' | 'search' | 'terminal'): string {
  if (/^wc\s+-l\b/.test(start)) return 'Counting lines';
  if (icon === 'files') return 'Listing files';
  if (icon === 'search') return 'Searching files';
  if (/^(?:cargo test|npm test|pytest|vitest)\b/.test(start)) return 'Running tests';
  if (/^(?:cargo check|npm run typecheck)\b/.test(start)) return 'Checking types';
  if (/^(?:cargo build|npm run build)\b/.test(start)) return 'Building the project';
  if (/^(?:cat|head|tail|sed -n)\b/.test(start)) return 'Reading files';
  const program = /^([a-zA-Z][\w.-]{0,30})(?=\s|$)/.exec(start)?.[1];
  return program ? `Running ${program}` : 'Shell command';
}

type ShellCaption = { command: string } & (
  | ({ icon: 'git' } & GitCaption)
  | { icon: 'files' | 'search' | 'terminal'; title: string }
);

// A large shell group can have hundreds of rows. The digest, preview and
// expanded timeline share one interpretation of each immutable receipt.
const captions = new WeakMap<ActivityRow, ShellCaption>();

export function shellCaption(row: ActivityRow): ShellCaption {
  const prior = captions.get(row);
  if (prior) return prior;
  const block = row.presentation?.content.find(part => part.type === 'shell');
  const command = block?.command.join('\n') || row.presentation?.headline || row.fallback?.object || row.summary;
  const git = gitActivity(command.trim());
  let caption: ShellCaption;
  if (git) {
    caption = { command, ...git, icon: 'git' };
  } else {
    const start = command.trim().replace(/^cd\s+[^;&\n]+(?:&&|;|\n)\s*/, '');
    const kind = fileCommand(start);
    caption = { command, title: shellTitle(start, kind), icon: kind };
  }
  captions.set(row, caption);
  return caption;
}
