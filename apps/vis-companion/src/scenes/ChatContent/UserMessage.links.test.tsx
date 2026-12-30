// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../../contract/fixtures/message-links.json';
import { SessionEventsContext } from '@/lib/session-events';
import type { SessionSubscriptionHub } from '@/lib/subscriptions';
import type { SseEvent } from '@/lib/types';
import { OpenSessionContext, SessionLinksContext } from '@/lib/open-session';
import { OpenPathContext } from '@/lib/open-path';
import { fileLinkLabel } from '@/lib/file-links';
import { longUrlLabel } from '@/lib/web-links';
import { UserMessage } from './ChatContent';
import { Markdown } from '@/components/Markdown/Markdown';
import { sessionRow } from '@/test-wire';

afterEach(cleanup);

it('names session links from the list and reads a missing title once for both messages', async () => {
  const known = 'd51567da-265e-46e4-b8de-b221d2b69163';
  const other = '83d1d828-d2a1-45b2-bbdc-4a5fea1ec354';
  const session = vi.fn().mockResolvedValue({ id: other, title: '  Another chat  ' });
  const client = {
    cachedSession: () => null,
    cachedSessions: () => [sessionRow({ id: known, title: 'Known chat' })],
    session,
  };
  const text = `vis_session_id#${known} and vis_session_id#${other}`;
  render(
    <SessionLinksContext.Provider value={client}>
      <UserMessage>{text}</UserMessage>
      <Markdown>{text}</Markdown>
    </SessionLinksContext.Provider>,
  );
  expect(screen.getAllByRole('link', { name: 'Known chat' })).toHaveLength(2);
  const links = await screen.findAllByRole('link', { name: 'Another chat' });
  expect(links).toHaveLength(2);
  for (const link of links) expect(link.querySelector('img')?.getAttribute('src')).toBe('/assets/vis-icon.svg');
  expect(links[0].getAttribute('href')).toBe(`vis://s/${other}`);
  expect(session).toHaveBeenCalledExactlyOnceWith(other);
});

it('keeps a renamed session title when a pending lookup finishes late', async () => {
  const sid = 'd51567da-265e-46e4-b8de-b221d2b69163';
  const client = {
    cachedSession: () => null,
    cachedSessions: () => null,
    session: vi.fn().mockResolvedValue({ id: sid, title: 'Old' }),
  };
  let receive!: (event: SseEvent) => void;
  const hub = { subscribeFleet(listener: typeof receive) { receive = listener; return () => {}; } } as unknown as SessionSubscriptionHub;
  render(
    <SessionEventsContext.Provider value={hub}>
      <SessionLinksContext.Provider value={client}>
        <Markdown>{`vis_session_id#${sid}`}</Markdown>
      </SessionLinksContext.Provider>
    </SessionEventsContext.Provider>,
  );
  await act(async () => receive({ type: 'session.title_updated', session_id: 'source', titled_session_id: sid, title: 'New' }));
  expect(screen.getByRole('link').textContent).toBe('New');
});

it.each([UserMessage, Markdown])('opens a marked session from transcript prose (%#)', (Message) => {
  const sid = 'd51567da-265e-46e4-b8de-b221d2b69163';
  const marker = `vis_session_id#${sid}`;
  const open = vi.fn();
  const text = `See (${marker}). ${sid} \`${marker}\` x${marker} ${marker}0`;
  render(
    <OpenSessionContext.Provider value={open}>
      <Message>{text}</Message>
    </OpenSessionContext.Provider>,
  );
  const link = screen.getByRole('link');
  expect(link.textContent).toBe(marker);
  expect(link.getAttribute('href')).toBe(`vis://s/${sid}`);
  expect(link.querySelector('img')).not.toBeNull();
  fireEvent.click(link);
  expect(open).toHaveBeenCalledWith(sid);
});

/** The links of a rendered message in order: a web link by its href, a file link by its text. */
function links(container: HTMLElement): string[] {
  return [...container.querySelectorAll('a, [data-slot="inline-button"]')].map(
    (link) => link.getAttribute('href') ?? link.textContent ?? '',
  );
}

// #446: link the URLs in the contract fixture.
it.each(fixture.cases)('links the bare URLs of a sent message: $name', ({ text, links: urls }) => {
  const view = render(
    <OpenPathContext.Provider value={vi.fn()}>
      <UserMessage>{text}</UserMessage>
    </OpenPathContext.Provider>,
  );
  // A file link shows the name of its file, as in an answer.
  expect([...new Set(links(view.container))]).toEqual(urls.map((url) => fileLinkLabel(url, url) ?? url));
  // The link shows the URL as the user typed it, or its short label when it is long
  // (contract web-link-labels.json), and a web link opens outside the app.
  for (const a of view.container.querySelectorAll('a')) {
    const href = a.getAttribute('href') ?? '';
    expect(a.textContent).toBe(longUrlLabel(href) ?? href);
    expect(a.getAttribute('target')).toBe('_blank');
  }
});

it('keeps the punctuation after a link as text of the bubble', () => {
  const view = render(<UserMessage>{'Open https://example.com/docs. Thanks'}</UserMessage>);
  expect(view.container.textContent).toContain('Open https://example.com/docs. Thanks');
});

// #449: a file URL in a message did nothing, so a recording on the gateway could not be played.
it('opens the file preview with the decoded path when a file URL is pressed', () => {
  const openPath = vi.fn();
  const view = render(
    <OpenPathContext.Provider value={openPath}>
      <UserMessage>{'Listen to file:///Users/me/Podcasts/my%20show.mp3.'}</UserMessage>
    </OpenPathContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'my show.mp3' }));
  expect(openPath).toHaveBeenCalledWith('/Users/me/Podcasts/my show.mp3');
  // A file URL never becomes a browser link.
  expect(view.container.querySelector('a')).toBeNull();
});

it('keeps a file URL as text when its encoding does not decode', () => {
  const view = render(
    <OpenPathContext.Provider value={vi.fn()}>
      <UserMessage>{'Broken file:///tmp/a%E0%A4%A.mp3 here'}</UserMessage>
    </OpenPathContext.Provider>,
  );
  expect(view.container.querySelector('a, [data-slot="inline-button"]')).toBeNull();
  expect(view.container.textContent).toContain('Broken file:///tmp/a%E0%A4%A.mp3 here');
});

it('names a file URL that nothing can open', () => {
  const view = render(<UserMessage>{'See file:///tmp/a.mp3 now'}</UserMessage>);
  expect(view.container.querySelector('a, [data-slot="inline-button"]')).toBeNull();
  expect(view.container.textContent).toContain('See a.mp3 now');
});

// GitHub markdown ends a bare URL only at a space, so the link of a JSON value took `"}` too.
it.each([
  ['{"branch": "main", "url": "https://github.com/a/b/commit/d8805abf"}', ['https://github.com/a/b/commit/d8805abf']],
  ['{"a":"https://a.example/x","b":"https://b.example/y"}', ['https://a.example/x', 'https://b.example/y']],
  ['Set {https://c.example/z} or https://d.example/w_(v).', ['https://c.example/z', 'https://d.example/w_(v)']],
])('ends a bare URL of an answer as in a sent message: %s', (text, urls) => {
  const view = render(<Markdown>{text}</Markdown>);
  expect(links(view.container)).toEqual(urls);
  // The cut characters stay in the answer as text.
  expect(view.container.textContent).toBe(text);
});

it('keeps a link that the author marked as written', () => {
  const view = render(<Markdown>{'<https://e.example/a"}> and [f](https://f.example/b"})'}</Markdown>);
  expect(links(view.container)).toEqual(['https://e.example/a%22%7D', 'https://f.example/b%22%7D']);
});

// #449: react-markdown dropped the file URL of a link that the model wrote, so it was dead text.
it('opens the file preview from a file link that the model wrote', () => {
  const openPath = vi.fn();
  const view = render(
    <OpenPathContext.Provider value={openPath}>
      <Markdown>{'The episode is [here](file:///Users/me/final/zero%20to%20demo.mp3).'}</Markdown>
    </OpenPathContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'here' }));
  expect(openPath).toHaveBeenCalledWith('/Users/me/final/zero to demo.mp3');
  expect(view.container.querySelector('a')).toBeNull();
});

// #449: an absolute path in a model link went to the gateway origin as a web link and gave 404.
it('opens the file preview from a model link that names an absolute path', () => {
  const openPath = vi.fn();
  const view = render(
    <OpenPathContext.Provider value={openPath}>
      <Markdown>{'Play [ton](/var/folders/x/my%20tone.mp3) now.'}</Markdown>
    </OpenPathContext.Provider>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'ton' }));
  expect(openPath).toHaveBeenCalledWith('/var/folders/x/my tone.mp3');
  expect(view.container.querySelector('a')).toBeNull();
  cleanup();
  // Without an opener the path stays text, never a link to the gateway origin.
  const plain = render(<Markdown>{'Play [ton](/var/folders/x/tone.mp3) or [root](/) now.'}</Markdown>);
  expect(plain.container.querySelector('a, [data-slot="inline-button"]')).toBeNull();
  expect(plain.container.textContent).toContain('Play ton or root now.');
});

// A model link to a file showed its whole path. It shows `name · L12`, as in the TUI.
it('shows a model link to a file as its name and line, and opens the same file', () => {
  const openPath = vi.fn();
  const view = render(
    <OpenPathContext.Provider value={openPath}>
      <Markdown>{'See [`apps/x/host.ts`](/Users/me/vis/apps/x/host.ts#L230) and [the bridge](/Users/me/vis/apps/x/host.ts#L9).'}</Markdown>
    </OpenPathContext.Provider>,
  );
  expect(view.container.textContent).toBe('See host.ts · L230 and the bridge.');
  fireEvent.click(screen.getByRole('button', { name: 'host.ts · L230' }));
  expect(openPath).toHaveBeenCalledWith('/Users/me/vis/apps/x/host.ts', 230);
});

it('marks a GitHub link and shortens one that only repeats its URL', () => {
  const view = render(
    <Markdown>
      {'See <https://github.com/blockether/vis/pull/412>, [the repo](https://github.com/blockether/vis) and https://github.com/a/b.'}
    </Markdown>,
  );
  const [pull, repo, bare] = view.container.querySelectorAll('a');
  expect(pull.textContent).toBe('blockether/vis#412');
  expect(bare.textContent).toBe('https://github.com/a/b');
  expect(bare.querySelector('svg')).not.toBeNull();
  expect(pull.getAttribute('href')).toBe('https://github.com/blockether/vis/pull/412');
  expect(pull.querySelector('svg')).not.toBeNull();
  expect(repo.textContent).toBe('the repo');
  expect(repo.querySelector('svg')).not.toBeNull();
});

it('keeps a GitHub URL whole in a sent message, with the mark', () => {
  const view = render(<UserMessage>{'https://github.com/a/b/pull/1'}</UserMessage>);
  const link = view.container.querySelector('a');
  expect(link?.textContent).toBe('https://github.com/a/b/pull/1');
  expect(link?.querySelector('svg')).not.toBeNull();
});

it.each([
  ['src/zażółć.rs:42:5', 'src/zażółć.rs'],
  ['file:///remote/src/main.rs#L42-L50', '/remote/src/main.rs'],
])('opens the session file at its first referenced line for %s', (href, path) => {
  const openPath = vi.fn();
  render(<OpenPathContext.Provider value={openPath}><Markdown>{`[source](${href})`}</Markdown></OpenPathContext.Provider>);
  fireEvent.click(screen.getByRole('button', { name: 'source' }));
  expect(openPath).toHaveBeenCalledWith(path, 42);
});

it('opens GitLab merge requests, and email with their original targets', () => {
  const view = render(<Markdown>{'<https://gitlab.com/group/sub/repo/-/merge_requests/8> [email](mailto:me@example.com)'}</Markdown>);
  const anchors = [...view.container.querySelectorAll('a')];
  expect(anchors.map((a) => [a.textContent, a.getAttribute('href')])).toEqual([
    ['group/sub/repo!8', 'https://gitlab.com/group/sub/repo/-/merge_requests/8'],
    ['email', 'mailto:me@example.com'],
  ]);
});

it('preserves the full address of a bare mail link', () => {
  const url = 'mailto:me@example.com?subject=Review';
  const view = render(<Markdown>{url}</Markdown>);
  expect(links(view.container)).toEqual([url]);
  expect(view.container.textContent).toBe(url);
});

it.each(['t3code://threads/remote/abc', 't3code-beta://new'])('leaves %s as text', (url) => {
  const view = render(<Markdown>{`${url} [thread](${url})`}</Markdown>);
  expect(view.container.textContent).toBe(url + ' thread');
  expect(view.container.querySelector('a, [data-slot="inline-button"]')).toBeNull();
});
