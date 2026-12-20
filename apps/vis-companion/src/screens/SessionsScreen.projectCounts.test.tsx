// @vitest-environment jsdom
import { screen, within } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';

import { listSession, renderSessionsScreen } from './sessions-screen-harness';

let restore = () => {};
afterEach(() => restore());

// Regression, user report (paraphrased: switching between gateways flickered the
// project list and then the numbers in it): the counts were a tally of the session
// windows this device had paged in, so a project of 400 read `1` until the whole
// list had drained, and re-derived itself on every gateway switch.
describe('what a project header counts', () => {
  it('gets rows and stable gateway totals in one list request', async () => {
    const overview = {
      projects: [
        {
          root: '/Users/dev/project',
          project_id: 'p-a',
          name: 'project',
          session_count: 400,
          live_count: 3,
          awaiting_count: 1,
          unread_count: 2,
          last_activity_ms: 1,
        },
      ],
      project_count: 1,
      session_count: 400,
      live_count: 3,
      awaiting_count: 1,
    };
    const view = renderSessionsScreen({
      machines: [
        {
          label: 'alpha',
          sessions: [listSession({ id: 'a1', title: 'First' })],
          routes: {
            '/v1/sessions': {
              sessions: [listSession({ id: 'a1', title: 'First' })],
              total: 1,
              has_more: false,
              overview,
            },
          },
        },
      ],
    });
    restore = view.restore;
    await screen.findByText('First');

    // The header counts nothing; it marks only that something is new.
    expect(screen.queryByText('400 sessions')).toBeNull();
    expect(screen.getByRole('img', { name: 'New' }).querySelector('svg')).toHaveClass('text-status-new');
    // One list read, and a project's own page is the only other (`listProjectPage`).
    expect(
      view.requests.filter(
        ({ path }) => path.startsWith('/v1/sessions?') && !path.includes('root='),
      ),
    ).toHaveLength(1);
    expect(view.requests.some(({ path }) => path === '/v1/projects/overview')).toBe(false);
  });
});

// Regression, user report (paraphrased: a project shows only its name, never its
// folder): a header prints the name once, with no path and no path title, also when an
// older gateway stored the path as the name.
describe('what a project header names', () => {
  it.each([
    { name: '~/project', root: '/Users/dev/project', shown: 'project' },
    { name: '/project', root: '/project', shown: 'project' },
    { name: '~/project', root: 'C:\\Users\\dev\\project', shown: 'project' },
    { name: 'C:\\Users\\dev\\project', root: 'C:\\Users\\dev\\project', shown: 'project' },
    { name: 'project', root: '/Users/dev/project', shown: 'project' },
    { name: 'project', root: '/Users/dev/work/project', shown: 'project' },
    { name: 'Billing API', root: '/Users/dev/work/project', shown: 'Billing API' },
  ])(
    'shows $name as $shown and never prints its folder',
    async ({ name, root, shown }) => {
      const session = listSession({ id: 'project-row', root });
      const view = renderSessionsScreen({
        machines: [
          {
            label: 'alpha',
            sessions: [session],
            routes: {
              '/v1/sessions': {
                sessions: [session],
                total: 1,
                has_more: false,
                overview: {
                  projects: [
                    {
                      root,
                      project_id: 'p-a',
                      name,
                      session_count: 1,
                      live_count: 0,
                      awaiting_count: 0,
                      last_activity_ms: 1,
                    },
                  ],
                  project_count: 1,
                  session_count: 1,
                  live_count: 0,
                  awaiting_count: 0,
                },
              },
            },
          },
        ],
      });
      restore = view.restore;
      const heading = await screen.findByRole('button', { name: `Collapse ${shown}` });
      const header = heading.closest('header')!;
      expect(within(header).getAllByText(shown)).toHaveLength(1);
      expect(header.textContent).not.toMatch(/[~/\\]/);
      const titles = Array.from(header.querySelectorAll('[title]'), (node) => node.getAttribute('title'));
      expect(titles.filter((title) => /[~/\\]/.test(title ?? ''))).toEqual([]);
    },
  );
});

// Regression, measured against a 1192-session machine: opening the list drained the
// WHOLE fleet — twelve serial windows per machine per poll, ~315 KB of rows re-cut
// into a page of ten — and every project header counted the part that had landed so
// far. The head window is all this device reads now, the totals ride beside it, and a
// project's own page is asked for by the group that paints it.
describe('a fleet far deeper than one window', () => {
  it('costs one list read per machine, and counts what the gateway holds', async () => {
    const deep = (prefix: string, count: number, perProject: number) =>
      Array.from({ length: count }, (_, index) =>
        listSession({
          id: `${prefix}-${index}`,
          title: `${prefix} ${index}`,
          root: `/Users/dev/${prefix}-p${Math.floor(index / perProject)}`,
          modified_at: new Date(Date.UTC(2024, 4, 1, 0, 0, count - index)).toISOString(),
        }),
      );
    const view = renderSessionsScreen({
      machines: [
        { label: 'alpha', sessions: deep('alpha', 1200, 150) },
        { label: 'beta', sessions: deep('beta', 30, 30) },
      ],
    });
    restore = view.restore;
    await screen.findByText('alpha 0');

    // Every project the machine holds has a band, whether or not a row of it was
    // in the window: eight of alpha's, however deep the last one sits.
    expect(view.getByLabelText('Expand alpha-p7')).toBeVisible();

    // ONE fleet read per machine, for the head window alone — no `after`, no walk.
    const fleetReads = view.requests.filter(
      ({ path }) => path.startsWith('/v1/sessions?') && !path.includes('root='),
    );
    expect(fleetReads).toHaveLength(2);
    expect(fleetReads.every(({ path }) => !path.includes('after='))).toBe(true);
    expect(new Set(fleetReads.map(({ machine }) => machine)).size).toBe(2);
  });
});
