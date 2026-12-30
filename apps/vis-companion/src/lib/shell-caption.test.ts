import { expect, it } from 'vitest';
import { gitActivity } from './shell-caption';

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
  ['git grep -n needle', 'Searching tracked files'],
  ['git', 'Git'],
  ['git custom-alias', 'Git'],
])('names the operation in %s', (command, title) => {
  expect(gitActivity(command)).toMatchObject({ title });
});

it.each([
  'echo "git status"', 'printf "text; git push"', 'gh run list', 'git-lfs status',
  'cat <<EOF\ngit push\nEOF', 'python -c "print(1)" && git status',
  'echo $(git log)', '# git commit', 'rg git', 'echo hi \\; git push',
])('does not label %s as Git', (command) => {
  expect(gitActivity(command)).toBeUndefined();
});
