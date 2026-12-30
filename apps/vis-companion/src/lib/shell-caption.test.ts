import { expect, it } from 'vitest';
import { shellAction, shellCaption } from './shell-caption';

it.each([
  ['git status', 'Checking Git status'],
  ['git status -sb', 'Checking changed files'],
  ['git status --porcelain=v2', 'Checking changed files'],
  ['git -C "path with spaces" -c color.ui=false --no-pager log --oneline', 'Reading commit history'],
  ['GIT_OPTIONAL_LOCKS=0 /usr/bin/git diff --stat', 'Reviewing change statistics'],
  ['env A=B git --git-dir=.git diff --staged', 'Reviewing staged changes'],
  ['cd "dir; git push" && git diff --check', 'Checking the diff'],
  ['git show HEAD', 'Inspecting a revision'],
  ['git show HEAD:file | head -15', 'Reading a file from Git'],
  ['git diff --name-only HEAD', 'Listing changed files'],
  ['set -e\ncd repo\ngit add .\ngit commit -m "fix; git push"\ngit push', 'Committing and pushing changes'],
  ['git commit -m "fix; git push"', 'Committing changes'],
  [String.raw`git commit -m "fix \"; git push"`, 'Committing changes'],
  ['git log --format="test && git push" # git commit', 'Reading commit history'],
  ['git diff -- --staged', 'Reviewing changes'],
  ['git diff --check || git push', 'Checking the diff'],
  ['git status; git log -1', 'Checking Git status'],
  ['git commit --amend --no-edit', 'Amending a commit'],
  ['git commit --dry-run', 'Checking a commit'],
  ['git commit -m "fix" && git status --short && git push', 'Committing and pushing changes'],
  ['git commit -m "fix" && echo done && git push', 'Committing and pushing changes'],
  ['git diff --stat --cached', 'Reviewing staged changes'],
  ['git push --dry-run', 'Checking a push'],
  ['git grep -n needle', 'Search'],
  ['git', 'Git'],
  ['git custom-alias', 'Git'],
])('names the operation in %s', (command, title) => {
  expect(shellAction(command)).toMatchObject({ title });
});

it.each([
  'echo "git status"', 'printf "text; git push"', 'gh run list', 'git-lfs status',
  'cat <<EOF\ngit push\nEOF', 'python -c "print(1)" && git status',
  'echo $(git log)', '# git commit', 'rg git', 'echo hi \\; git push',
])('does not label %s as Git', (command) => {
  expect(shellAction(command).icon).not.toBe('git');
});

it.each([
  ['cd "a;b" && env CI=1 /bin/cargo +stable test --workspace', 'cargo', 'Running Rust tests'],
  ['cargo clippy --all-targets', 'cargo', 'Running Clippy'],
  ['cargo fmt --check', 'cargo', 'Checking Rust formatting'],
  ['cargo check', 'cargo', 'Checking Rust code'],
  ['set -e\ncd web\nnpm run --silent test:typography', 'npm', 'Testing typography'],
  ['npm --prefix web run -s test:spacing', 'npm', 'Testing spacing'],
  ['npm run build:web', 'npm', 'Building web app'],
  ['npm ci', 'npm', 'Installing dependencies'],
  ['npx --yes tsc --noEmit', 'npm', 'Checking types'],
  ['npx vitest run', 'npm', 'Running tests'],
  ['gh -R owner/repo pr view 12', 'github', 'Viewing a pull request'],
  ['gh run watch 234', 'github', 'Watching a workflow run'],
  ['gh search code pattern', 'github', 'Searching GitHub code'],
  ['gh api -H private endpoint', 'github', 'Calling the GitHub API'],
  ['git grep -n "cargo build"', 'search', 'Search'],
  ['rg --files-with-matches src', 'search', 'Search'],
  ['rg --files src', 'files', 'Listing files'],
  ['grep -rnE word src | head', 'search', 'Search'],
  ['cat README.md', 'read', 'Reading files'],
  ['sed -n 1,20p file', 'read', 'Reading files'],
  ['python3 -m pytest -q', 'python', 'Running Python tests'],
  ['node -e "npm run test"', 'node', 'Running JavaScript'],
  ['cua-driver call click', 'desktop', 'Clicking in a window'],
  ['python3.14 -c "print(2)"', 'python', 'Running Python'],
  ['npm run install', 'npm', 'Running npm script install'],
  ['npx tsc --noEmit', 'npm', 'Checking types'],
  ['command -v rg', 'terminal', 'Running command'],
  ['.github/scripts/dev-web', 'build', 'Building Companion'],
  ['echo "grep -i needle"', 'terminal', 'Running echo'],
  ['spel open https://example.test', 'terminal', 'Running spel'],
  ['npmx run test', 'terminal', 'Running npmx'],
])('classifies the program in %s without running the script', (command, icon, title) => {
  const caption = shellCaption({
    id: 'command', sequence: 1, presenter: 'shell', operation: 'bash', state: 'succeeded',
    summary: command, signal: 'external', resources: [], evidence: [],
  });
  expect(caption).toMatchObject({ icon, title, command });
});

it.each([
  ['git -C dir grep -n -e "hello world" -- src', 'hello world'],
  ['rg --type-not rust -g "*.ts" -e needle', 'needle'],
  ['rg -t js --color always "foo|bar" src', 'foo|bar'],
  ['grep --color needle file', 'needle'],
  ['rg -- --files', '--files'],
  ['grep -in -enotice path', 'notice'],
  ['grep -f patterns.txt src', undefined],
  ['grep -i "" src', ''],
  ['git grep --regexp=word src', 'word'],
])('finds the search target in %s', (command, query) => {
  const action = shellAction(command);
  expect(action.icon).toBe('search');
  expect(action.query).toBe(query);
});
