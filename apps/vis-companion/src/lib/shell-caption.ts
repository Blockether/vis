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
export const shellLabels = {
  terminal: 'Shell', git: 'Git', github: 'GitHub', cargo: 'Cargo', npm: 'npm', node: 'Node.js',
  python: 'Python', search: 'Search', files: 'Files', read: 'Read', network: 'HTTP',
  process: 'Processes', build: 'Build', image: 'Images', desktop: 'Desktop', vis: 'Vis',
};
export type ShellIcon = keyof typeof shellLabels;
type Action = { icon: ShellIcon; title: string; file?: string; query?: string };
type ShellCaption = Action & { command: string };

// Read simple commands only. Quoted commit messages, comments and heredoc
// bodies cannot introduce another action. Never expand shell expressions.
function* commands(text: string) {
  let words: string[] = [];
  let word = '';
  let quote = '';
  let quoted = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (c === '\\' && quote !== "'") {
      const next = text[++i];
      if (next && next !== '\n') {
        if (quote && !['"', '\\', '$', '`'].includes(next)) word += '\\';
        word += next;
      }
    } else if (quote) {
      if (c === quote) quote = '';
      else word += c;
    } else if (c === '"' || c === "'") {
      quote = c;
      quoted = true;
    } else if ((c === '#' && !word && !quoted) || c === '`' || c === '(' || (c === '<' && text[i + 1] === '<')) {
      break;
    } else if (/\s|[;&|]/.test(c)) {
      if (word || quoted) words.push(word);
      word = '';
      quoted = false;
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
  if ((word || quoted) && !quote) words.push(word);
  if (words.length) yield words;
}

function* programs(text: string) {
  for (const words of commands(text)) {
    let i = 0;
    while (/^(?:env|command|exec|[A-Za-z_]\w*=.*)$/.test(words[i])) {
      if (words[i] === 'command' && words[i + 1]?.startsWith('-')) break;
      i++;
    }
    if (i === words.length || ['cd', 'set', 'export'].includes(words[i])) continue;
    const name = words[i].replace(/^.*[/\\]/, '').replace(/\.(exe|cmd)$/i, '');
    yield { name: /^python3\.\d+$/.test(name) ? 'python3' : name, args: words.slice(i + 1) };
  }
}

function search(args: string[], ripgrep = false): Action {
  let query: string | undefined;
  for (let i = 0; i < args.length; i++) {
    const arg = args[i];
    if (arg === '--') { query = args[i + 1]; break; }
    if (ripgrep && arg === '--files') return { icon: 'files', title: 'Listing files' };
    if (arg.startsWith('-f') || arg === '--file' || arg.startsWith('--file=')) break;
    if (arg === '-e' || arg === '--regexp') { query = args[i + 1]; break; }
    if (arg.startsWith('-e')) { query = arg.slice(2); break; }
    if (arg.startsWith('--regexp=')) { query = arg.slice(9); break; }
    if (!arg.startsWith('-')) { query = arg; break; }
    if (/^(-[ABCm]|--(?:after-context|before-context|context|max-count|include|exclude|exclude-dir))$/.test(arg)
      || (ripgrep && /^(-[gtT]|--(?:glob|iglob|type(?:-not)?|sort|sortr|encoding|color))$/.test(arg))) i++;
  }
  return { icon: 'search', title: 'Search', query };
}

function gitOperation(words: string[]): GitAction | Action {
  let i = 0;
  while (words[i]?.startsWith('-')) {
    if (['-C', '-c', '--git-dir', '--work-tree', '--config-env', '--namespace'].includes(words[i])) i++;
    i++;
  }
  const op = words[i++];
  if (op === 'grep') return search(words.slice(i));
  const flags = new Set<string>();
  while (words[i]?.startsWith('-') && words[i] !== '--') flags.add(words[i++]);
  // A revision and a file at that revision are different requests.
  if (op === 'show') {
    const file = /^[^:]*:(.+)$/.exec(words[i])?.[1];
    if (file && !file.endsWith('/') && !file.startsWith('/')) return { icon: 'git', title: 'Reading a file from Git', file };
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

const githubTasks = {
  'run list': 'Listing workflow runs', 'run view': 'Inspecting a workflow run',
  'run cancel': 'Cancelling a workflow run', 'run watch': 'Watching a workflow run',
  'run rerun': 'Rerunning a workflow', 'run download': 'Downloading workflow artifacts',
  'workflow list': 'Listing workflows', 'workflow view': 'Inspecting a workflow', 'workflow run': 'Starting a workflow',
  'pr list': 'Listing pull requests', 'pr view': 'Viewing a pull request', 'pr checks': 'Checking pull request status',
  'pr diff': 'Reviewing pull request changes', 'pr merge': 'Merging a pull request',
  'pr create': 'Creating a pull request', 'pr checkout': 'Checking out a pull request',
  'issue list': 'Listing issues', 'issue view': 'Reading an issue', 'issue create': 'Creating an issue',
  'search code': 'Searching GitHub code', 'search repos': 'Searching GitHub repositories',
  'search prs': 'Searching pull requests', 'search issues': 'Searching GitHub issues',
  'repo view': 'Viewing a repository', 'repo list': 'Listing repositories', 'repo create': 'Creating a repository',
  'release list': 'Listing releases', 'release view': 'Checking a release', 'release create': 'Creating a release',
};

const cargoTasks = {
  build: 'Building Rust project', b: 'Building Rust project', check: 'Checking Rust code',
  test: 'Running Rust tests', t: 'Running Rust tests', clippy: 'Running Clippy',
  run: 'Running Rust project', r: 'Running Rust project', doc: 'Building Rust docs',
  install: 'Installing Rust tools', update: 'Updating Rust dependencies', clean: 'Cleaning build artifacts',
  tree: 'Checking Rust dependencies',
};

const npmTasks = {
  test: 'Running tests', 'test:layout': 'Testing layout', 'test:spacing': 'Testing spacing',
  'test:typography': 'Testing typography', 'test:design': 'Testing design', 'test:overlays': 'Testing overlays',
  lint: 'Linting code', typecheck: 'Checking types', build: 'Building the project', 'build:web': 'Building web app',
  dev: 'Starting development server', start: 'Starting the app', look: 'Checking the UI', format: 'Formatting code',
};

function lookup<T extends object>(table: T, key: string) {
  return Object.hasOwn(table, key) ? table[key as keyof T] : undefined;
}

function githubTitle(args: string[]) {
  const words: string[] = [];
  for (let i = 0; i < args.length && words.length < 2; i++) {
    if (args[i] === '-R' || args[i] === '--repo') i++;
    else if (!args[i].startsWith('--repo=')) words.push(args[i]);
  }
  if (words[0] === 'api') return 'Calling the GitHub API';
  return lookup(githubTasks, words.join(' ')) ?? 'Using GitHub CLI';
}

function cargoTitle(args: string[]) {
  const task = args.find(arg => !arg.startsWith('-') && !arg.startsWith('+')) ?? '';
  if (task === 'fmt') return args.includes('--check') ? 'Checking Rust formatting' : 'Formatting Rust code';
  if (task === 'nextest' && args.includes('run')) return 'Running Rust tests';
  return lookup(cargoTasks, task) ?? 'Running Cargo';
}

function npmTask(args: string[]) {
  let script = false;
  for (let i = 0; i < args.length; i++) {
    const arg = args[i];
    if (['--prefix', '-w', '--workspace'].includes(arg)) i++;
    else if (!script && (arg === 'run' || arg === 'run-script')) script = true;
    else if (!arg.startsWith('-')) return { script, task: !script && arg === 't' ? 'test' : arg };
  }
  return { script, task: '' };
}

function npmTitle({ task, script }: ReturnType<typeof npmTask>) {
  const known = lookup(npmTasks, task);
  if (known) return known;
  if (script) return /^[\w:.-]{1,48}$/.test(task) ? 'Running npm script ' + task : 'Running npm script';
  if (['ci', 'install', 'i'].includes(task)) return 'Installing dependencies';
  if (task === 'update') return 'Updating dependencies';
  if (task === 'audit') return 'Auditing dependencies';
  if (task === 'publish') return 'Publishing a package';
  if (task === 'init') return 'Initializing a package';
  return 'Running npm';
}

function npxTitle(args: string[]) {
  const [tool, task] = args.slice(args.findIndex(arg => !arg.startsWith('-')));
  if (tool === 'tsc') return args.includes('--noEmit') ? 'Checking types' : 'Running TypeScript';
  if (tool === 'vite') return task === 'build' ? 'Building with Vite' : 'Running Vite';
  if (tool === 'vitest' || (tool === 'playwright' && task === 'test')) return 'Running tests';
  if (tool === 'eslint' || tool === 'oxlint') return 'Linting code';
  if (tool === 'prettier') return 'Checking formatting';
  return 'Running npx';
}

function programAction(name: string, args: string[]): Action {
  switch (name) {
    case 'gh': return { icon: 'github', title: githubTitle(args) };
    case 'cargo': return { icon: 'cargo', title: cargoTitle(args) };
    case 'rustfmt': return { icon: 'cargo', title: args.includes('--check') ? 'Checking Rust formatting' : 'Formatting Rust code' };
    case 'vis': if (args[0] === 'web') return { icon: 'vis', title: 'Running Vis web' }; break;
    case 'cua-driver':
      if (args[0] === 'call' && args[1] === 'get_window_state') return { icon: 'desktop', title: 'Inspecting a window' };
      if (args[0] === 'call' && args[1] === 'click') return { icon: 'desktop', title: 'Clicking in a window' };
      return { icon: 'desktop', title: 'Using the desktop' };
    case 'npx': return { icon: 'npm', title: npxTitle(args) };
    case 'vitest': return { icon: 'npm', title: 'Running tests' };
    case 'grep': case 'egrep': case 'fgrep': return search(args);
    case 'rg': case 'ripgrep': return search(args, true);
    case 'ls': case 'tree': case 'find': return { icon: 'files', title: 'Listing files' };
    case 'cat': case 'head': case 'tail': return { icon: 'read', title: 'Reading files' };
    case 'sed': if (args[0] === '-n') return { icon: 'read', title: 'Reading files' }; break;
    case 'wc': if (args[0] === '-l') return { icon: 'read', title: 'Counting lines' }; break;
    case 'rm': return { icon: 'files', title: 'Removing files' };
    case 'mv': return { icon: 'files', title: 'Moving files' };
    case 'cp': return { icon: 'files', title: 'Copying files' };
    case 'mkdir': return { icon: 'files', title: 'Creating directories' };
    case 'ps': return { icon: 'process', title: 'Checking processes' };
    case 'sips': return { icon: 'image', title: 'Processing images' };
    case 'dev-web': return { icon: 'build', title: 'Building Companion' };
    case 'curl': return { icon: 'network', title: args.some(arg => /^-[a-zA-Z]*I[a-zA-Z]*$|^--head$/.test(arg))
      ? 'Checking HTTP headers' : 'Sending an HTTP request' };
    case 'node': case 'nodejs':
      if (args[0] === '-e' || args[0] === '--eval') return { icon: 'node', title: 'Running JavaScript' };
      return { icon: 'node', title: 'Running Node.js script', file: /\.(?:[cm]?js|ts)$/.test(args[0]) ? args[0] : undefined };
    case 'pytest': case 'python': case 'python3':
      if (name === 'pytest' || (args[0] === '-m' && ['pytest', 'unittest'].includes(args[1]))) {
        return { icon: 'python', title: 'Running Python tests' };
      }
      if (args[0] === '-c' || args[0] === '-m') return { icon: 'python', title: 'Running Python' };
      return { icon: 'python', title: 'Running Python script', file: args[0]?.endsWith('.py') ? args[0] : undefined };
  }
  return { icon: 'terminal', title: /^[a-zA-Z][\w.-]{0,30}$/.test(name) ? 'Running ' + name : 'Shell command' };
}

export function shellAction(command: string): Action {
  if (command === 'git') return { icon: 'git', title: gitTitles.unknown };
  const rest = programs(command);
  const first = rest.next().value;
  if (!first) return { icon: 'terminal', title: 'Shell command' };
  const { name, args } = first;
  if (name === 'npm') {
    const task = npmTask(args);
    const next = task.task === 'test' ? rest.next().value : undefined;
    const lint = next?.name === 'npm' && npmTask(next.args).task === 'lint';
    return { icon: 'npm', title: lint ? 'Running tests and linting' : npmTitle(task) };
  }
  if (name !== 'git') return programAction(name, args);
  let action = gitOperation(args);
  for (const program of rest) {
    if (['echo', 'printf'].includes(program.name)) continue;
    if (program.name !== 'git') break;
    const next = gitOperation(program.args);
    if (next === 'push') {
      action = action === 'commit' || action === 'amend' ? 'commitPush' : 'push';
      break;
    }
    if (next === 'commit' || next === 'amend') action = next;
  }
  return typeof action === 'object' ? action : { icon: 'git', title: gitTitles[action] };
}

// A large shell group can have hundreds of rows. The digest, preview and
// expanded timeline share one interpretation of each immutable receipt.
const captions = new WeakMap<ActivityRow, ShellCaption>();

export function shellCaption(row: ActivityRow): ShellCaption {
  const prior = captions.get(row);
  if (prior) return prior;
  const block = row.presentation?.content.find(part => part.type === 'shell');
  const command = block?.command.join('\n') || row.presentation?.headline || row.fallback?.object || row.summary;
  const caption = { command, ...shellAction(command.trim()) };
  captions.set(row, caption);
  return caption;
}
