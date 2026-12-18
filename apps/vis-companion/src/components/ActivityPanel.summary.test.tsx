// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { ActivityPanel } from './ActivityPanel';
import {
  activityProjectionFromWire,
  type ActivityProjection,
  type ActivityTextFormat,
} from '../lib/activity';
import { ACTIVITY_RESULTS } from '../dev/story-data';

const issue = '[#252](https://github.com/Blockether/vis/issues/252)';

function activity(format?: ActivityTextFormat, state = 'succeeded'): ActivityProjection {
  const projection = structuredClone(ACTIVITY_RESULTS);
  projection.rows = [
    {
      ...projection.rows[0],
      operation: 'vis.issue_find',
      state: state as ActivityProjection['rows'][number]['state'],
      resources: [],
      evidence: [],
      children: undefined,
      error_summary: undefined,
      presentation: {
        headline: 'Find issues',
        summary: `query: ${issue}`,
        ...(format ? { summary_format: format } : {}),
        content: [{ type: 'text', text: 'Full issue result' }],
        sections: [
          {
            headline: 'Related issues',
            summary: issue,
            ...(format ? { summary_format: format } : {}),
            content: [{ type: 'text', text: 'Related issue detail' }],
          },
        ],
      },
    },
  ];
  return projection;
}

function paint(projection: ActivityProjection) {
  const view = render(<ActivityPanel activity={projection} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  return view;
}

// Regression #254: explicitly marked summaries must retain links while collapsed.
describe('Activity presentation summary links', () => {
  it('admits the declared format on root and section summaries', () => {
    const projection = activity('markdown');
    expect(activityProjectionFromWire(projection)).toEqual(projection);
  });

  it.each([
    ['html', false], [null, false], [42, false],
    ['html', true], [null, true], [42, true],
  ])('rejects unsupported summary format %j (section: %s)', (format, section) => {
    const projection = activity('markdown');
    const presentation = projection.rows[0].presentation!;
    Object.assign(section ? presentation.sections![0] : presentation, { summary_format: format });
    expect(activityProjectionFromWire(projection)).toBeNull();
  });

  it.each(['running', 'succeeded', 'failed', 'cancelled'])(
    'keeps links outside disclosure buttons for %s rows',
    (state) => {
      paint(activity('markdown', state));
      const root = screen.getByRole('button', { name: /Find issues/ });
      // A closed step is its head line alone, so only its own summary link shows.
      expect(screen.getAllByRole('link', { name: '#252' })).toHaveLength(1);
      expect(screen.queryByRole('button', { name: /Related issues/ })).toBeNull();
      fireEvent.click(root);
      const section = screen.getByRole('button', { name: /Related issues/ });
      const links = screen.getAllByRole('link', { name: '#252' });
      expect(links).toHaveLength(2);
      for (const link of links) {
        expect(link.closest('button')).toBeNull();
        expect(link).toHaveAttribute('href', 'https://github.com/Blockether/vis/issues/252');
        expect(link).toHaveAttribute('rel', 'noopener noreferrer');
        fireEvent.click(link);
        expect(root).toHaveAttribute('aria-expanded', 'true');
        expect(section).toHaveAttribute('aria-expanded', 'false');
      }
      expect(screen.queryByText('Related issue detail')).toBeNull();
      fireEvent.click(section);
      expect(screen.getAllByRole('link', { name: '#252' })).toHaveLength(2);
      expect(screen.getByText('Related issue detail')).toBeInTheDocument();
    },
  );

  it.each([undefined, 'inline'] as const)('keeps %s summaries literal', (format) => {
    paint(activity(format));
    expect(screen.queryByRole('link')).toBeNull();
    expect(screen.getByText(`query: ${issue}`)).toBeInTheDocument();
    fireEvent.click(screen.getByRole('button', { name: /Find issues/ }));
    expect(screen.getByText(issue)).toBeInTheDocument();
  });

  it('never treats an engine error as authored Markdown', () => {
    const projection = activity('markdown', 'failed');
    projection.rows[0].error_summary = `Error ${issue}`;
    projection.rows[0].presentation!.sections = [];
    paint(projection);
    // The head keeps the extension's authored summary, links and all. The engine's own line
    // waits inside the step and arrives literal, never as Markdown.
    expect(screen.queryByText(`Error ${issue}`)).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /Find issues/ }));
    expect(screen.getByText(`Error ${issue}`).querySelector('a')).toBeNull();
    expect(screen.getAllByRole('link')).toHaveLength(1);
  });

  it('does not create unsafe links, media, HTML or block markup', () => {
    const projection = activity('markdown');
    projection.rows[0].presentation!.summary =
      '[js](javascript:alert(1)) [file](file:///tmp/log) [relative](/settings) ' +
      '![image](https://example.com/image.png) <img src=x> **bold**';
    projection.rows[0].presentation!.sections = [];
    paint(projection);
    const summary = document.querySelector('[data-activity-summary]')!;
    expect(summary.querySelector('a, img, p, h1, ul, table')).toBeNull();
    expect(summary.querySelector('strong')).toHaveTextContent('bold');
  });
});

// Regression, session 9824ba74: js.run_tests ended 31 failed inside a call that succeeded.
describe('Activity header with a failed check', () => {
  it('counts a failed test verdict in the closed header', () => {
    const projection = structuredClone(ACTIVITY_RESULTS);
    projection.rows = [{
      ...projection.rows[0], id: 'tests', operation: 'js.run_tests', state: 'succeeded',
      children: undefined, error_summary: undefined, resources: [], evidence: [],
      presentation: { headline: 'js.run_tests', summary: '31 failed, 23 passed', verdict: 'failed', content: [] },
    }];
    render(<ActivityPanel activity={projection} />);
    expect(screen.getByRole('button', { name: 'Expand Activity' })).toHaveTextContent('1 fail');
  });
});
