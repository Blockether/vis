import { describe, expect, it } from 'vitest';

import { forgeLabel, gitHubLabel, isGitHubUrl, repeatsUrl } from './web-links';

describe('gitHubLabel', () => {
  it.each([
    ['https://github.com/blockether', 'blockether'],
    ['https://github.com/blockether/vis', 'blockether/vis'],
    ['https://github.com/blockether/vis.git', 'blockether/vis'],
    ['https://github.com/blockether/vis/pull/412', 'blockether/vis#412'],
    ['https://github.com/blockether/vis/issues/9', 'blockether/vis#9'],
    ['https://github.com/blockether/vis/commit/bf1256e8b0c1d2e3', 'blockether/vis@bf1256e'],
    ['https://github.com/blockether/vis/releases/tag/v1.2.0', 'blockether/vis@v1.2.0'],
    ['https://github.com/blockether/vis/blob/main/src/lib/a.ts', 'a.ts'],
    ['https://github.com/blockether/vis/blob/main/src/lib/a.ts#L12', 'a.ts · L12'],
    ['https://github.com/blockether/vis/blob/main/src/lib/a.ts#L12-L30', 'a.ts · L12-30'],
    ['https://github.com/blockether/vis/tree/main/apps/vis-companion', 'vis/apps/vis-companion'],
    ['https://github.com/blockether/vis/actions', 'blockether/vis'],
  ])('%s -> %s', (href, label) => {
    expect(gitHubLabel(href)).toBe(label);
  });

  it('leaves other sites alone', () => {
    expect(gitHubLabel('https://gitlab.com/a/b')).toBeNull();
    expect(gitHubLabel('https://github.com/')).toBeNull();
    expect(gitHubLabel('not a url')).toBeNull();
    expect(isGitHubUrl('https://notgithub.com/a')).toBe(false);
  });
});

describe('repeatsUrl', () => {
  it('knows a label that only repeats the target', () => {
    expect(repeatsUrl('https://github.com/a/b', 'https://github.com/a/b')).toBe(true);
    expect(repeatsUrl('github.com/a/b/', 'https://github.com/a/b')).toBe(true);
    expect(repeatsUrl('the repo', 'https://github.com/a/b')).toBe(false);
  });
});

it.each([
  ['https://codeberg.org/org/repo/pulls/12', 'org/repo#12'],
  ['https://bitbucket.org/org/repo/pull-requests/12', 'org/repo#12'],
  ['https://gitlab.com/org/sub/repo/-/blob/main/src/a.rs#L12-18', 'a.rs · L12-18'],
])('names the forge target %s', (url, name) => expect(forgeLabel(url)).toBe(name));
