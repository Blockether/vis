// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { LiveViewPanel } from './LiveView';
import type { LiveView } from '../lib/live-view';
import type { ViewLog } from '../lib/wire.generated';

afterEach(cleanup);
const view = (lines = ['ok', 'ERROR [disk]', 'error again'], total = lines.length): LiveView => ({
  id: 'search-view',
  title: 'Build',
  seq: total,
  nodes: [
    {
      id: 'log',
      type: 'log',
      label: 'Build log',
      lines,
      total_lines: total,
      window_lines: 3,
      default_expanded: true,
    },
  ],
});
const page = (lines = ['ERROR [disk]'], from = 0, matched = 1, total = 500): ViewLog => ({
  node_id: 'log',
  from,
  lines,
  matched,
  total,
  line_numbers: lines.map((_, i) => from + i + 10),
});
function search(query: string) {
  const field = screen.getByRole('searchbox', { name: 'Search Build log' });
  fireEvent.change(field, { target: { value: query } });
  fireEvent.submit(field.closest('form')!);
}
const output = () => screen.getByRole('region', { name: 'Build log output' }).textContent;

describe('log search', () => {
  it('matches literal text without case sensitivity and clears with Escape', () => {
    render(<LiveViewPanel view={view()} />);
    search('[DISK]');
    expect(output()).toContain('2: ERROR [disk]');
    expect(output()).not.toContain('error again');
    expect(screen.getByText(/1 matches/)).toBeVisible();
    fireEvent.keyDown(screen.getByRole('searchbox'), { key: 'Escape' });
    expect(output()).toContain('error again');
    search('.*');
    expect(screen.getByText('No matching lines.')).toBeVisible();
  });

  it('labels a local-only search when history is unavailable', () => {
    render(<LiveViewPanel view={view(['error visible'], 500)} />);
    search('error');
    expect(screen.getByText(/Loaded lines only/)).toBeVisible();
    expect(output()).toContain('500: error visible');
  });

  it('searches the durable record and pages by match offset, not source line', async () => {
    const load = vi
      .fn()
      .mockResolvedValueOnce({ ...page(['ERROR [disk]'], 0, 201), page_offsets: [null, 200] })
      .mockResolvedValueOnce({ ...page(['error last'], 200, 201), page_offsets: [0, null] });
    render(<LiveViewPanel view={view(['latest'])} load={load} />);
    search('ERROR');
    await waitFor(() => expect(output()).toContain('10: ERROR [disk]'));
    expect(load).toHaveBeenCalledWith('log', 0, 200, 'ERROR');
    expect(screen.getByText(/201 matches.*500 recorded lines/)).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Next matches' }));
    await waitFor(() => expect(output()).toContain('error last'));
    expect(load).toHaveBeenLastCalledWith('log', 200, 200, 'ERROR');
    expect(screen.getByRole('button', { name: 'Next matches' })).toHaveProperty('disabled', true);
  });

  it('uses the gateway offsets even when the match count suggests a different page', async () => {
    const load = vi.fn()
      .mockResolvedValueOnce({ ...page(['first'], 0, 3), page_offsets: [null, 2] })
      .mockResolvedValueOnce({ ...page(['last'], 2, 500), page_offsets: [1, null] })
      .mockResolvedValueOnce({ ...page(['previous'], 1, 500), page_offsets: [0, 2] });
    render(<LiveViewPanel view={view(['latest'])} load={load} />);
    search('text');
    fireEvent.click(await screen.findByRole('button', { name: 'Next matches' }));
    await waitFor(() => expect(output()).toContain('last'));
    expect(load).toHaveBeenLastCalledWith('log', 2, 200, 'text');
    expect(screen.getByRole('button', { name: 'Next matches' })).toBeDisabled();
    fireEvent.click(screen.getByRole('button', { name: 'Previous matches' }));
    await waitFor(() => expect(output()).toContain('previous'));
    expect(load).toHaveBeenLastCalledWith('log', 1, 200, 'text');
  });

  it('keeps the last page and its previous offset when the next read fails', async () => {
    const load = vi.fn()
      .mockResolvedValueOnce({ ...page(['first'], 0, 3), page_offsets: [null, 1] })
      .mockResolvedValueOnce({ ...page(['second'], 1, 3), page_offsets: [0, 2] })
      .mockRejectedValueOnce(new Error('offline'))
      .mockResolvedValueOnce({ ...page(['first again'], 0, 3), page_offsets: [null, 1] });
    render(<LiveViewPanel view={view(['latest'])} load={load} />);
    search('text');
    fireEvent.click(await screen.findByRole('button', { name: 'Next matches' }));
    await waitFor(() => expect(output()).toContain('second'));
    fireEvent.click(screen.getByRole('button', { name: 'Next matches' }));
    await screen.findByRole('alert');
    expect(output()).toContain('second');
    fireEvent.click(screen.getByRole('button', { name: 'Previous matches' }));
    await waitFor(() => expect(output()).toContain('first again'));
    expect(load).toHaveBeenLastCalledWith('log', 0, 200, 'text');
    expect(load).toHaveBeenCalledTimes(4);
  });

  it('ignores an older response after a new query and after clearing', async () => {
    let resolveOld!: (value: ViewLog) => void;
    const load = vi
      .fn()
      .mockImplementationOnce(
        () =>
          new Promise<ViewLog>((resolve) => {
            resolveOld = resolve;
          }),
      )
      .mockResolvedValueOnce(page(['new match']));
    render(<LiveViewPanel view={view()} load={load} />);
    search('old');
    search('new');
    await waitFor(() => expect(output()).toContain('new match'));
    fireEvent.click(screen.getByRole('button', { name: 'Clear search' }));
    await act(async () => resolveOld(page(['old match'])));
    expect(output()).not.toContain('old match');
    expect(output()).toContain('error again');
  });

  it('reports a failed read and retries the same query', async () => {
    const load = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValueOnce(page());
    render(<LiveViewPanel view={view()} load={load} />);
    search('error');
    expect(await screen.findByRole('alert')).toHaveProperty(
      'textContent',
      'Could not read log. Try again.',
    );
    fireEvent.click(screen.getByRole('button', { name: 'Refresh results' }));
    await waitFor(() => expect(output()).toContain('ERROR [disk]'));
    expect(load).toHaveBeenLastCalledWith('log', 0, 200, 'error');
  });

  it('keeps a labelled snapshot while new output arrives and refreshes it', async () => {
    const load = vi
      .fn()
      .mockResolvedValueOnce(page(['error before'], 0, 1, 3))
      .mockResolvedValueOnce(page(['error before', 'error after'], 0, 2, 4));
    const rendered = render(<LiveViewPanel view={view()} load={load} />);
    search('error');
    await waitFor(() => expect(output()).toContain('error before'));
    rendered.rerender(<LiveViewPanel view={view(['error before', 'error after'])} load={load} />);
    expect(screen.getByText('Log changed. Refresh results.')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Refresh results' }));
    await waitFor(() => expect(output()).toContain('error after'));
    expect(screen.queryByText('Log changed. Refresh results.')).toBeNull();
  });

  it('searches a nested receipt without activating producer controls', async () => {
    const load = vi.fn().mockResolvedValue(page());
    const onActivate = vi.fn();
    const saved = view();
    saved.nodes = [{ id: 'group', type: 'flex', direction: 'column', children: saved.nodes }];
    render(<LiveViewPanel view={saved} load={load} isSettled onActivate={onActivate} />);
    fireEvent.click(screen.getByRole('button', { name: 'Build log' }));
    search('error');
    await waitFor(() => expect(output()).toContain('ERROR [disk]'));
    expect(onActivate).not.toHaveBeenCalled();
  });
});

it('preserves #209 text, styles and line numbers in a closed searchable receipt', async () => {
  const saved = view(['WARN current', 'ERROR <script>literal</script>', 'plain']);
  const log = saved.nodes[0];
  if (log.type !== 'log') throw new Error('fixture');
  log.line_tones = ['warn', 'error', null];
  const load = vi.fn().mockResolvedValue({ ...page(['ERROR older']), line_tones: ['error'] });
  const { container } = render(<LiveViewPanel view={saved} isSettled load={load} />);
  fireEvent.click(screen.getByRole('button', { name: 'Build log' }));
  expect(output()).toBe(log.lines.join('\n'));
  expect(container.querySelector('script')).toBeNull();
  expect(screen.getByTitle('Severity: warn').textContent).toContain('WARN current');
  search('ERROR');
  await waitFor(() => expect(output()).toBe('10: ERROR older'));
  expect(screen.getByTitle('Severity: error').textContent).toBe('10: ERROR older');
  fireEvent.click(screen.getByRole('button', { name: 'Clear search' }));
  expect(output()).toBe(log.lines.join('\n'));
});

// A live view shows the LOG, not a tail of it: the styled lines before the window
// arrive on their own, and reading them never disturbs the run's own controls.
it('paints the earlier styled lines unasked while retaining Stop and independent status', async () => {
  const load = vi.fn().mockImplementation(async (nodeId, from) => ({
    ...page([`WARN page ${from}`], from, 1000, 1000),
    node_id: nodeId,
    line_tones: ['warn'],
  }));
  const live = view(['latest'], 1000);
  live.nodes.unshift({
    id: 'status',
    type: 'status',
    text: 'Failed promptly',
    tone: 'error',
  });
  render(<LiveViewPanel view={live} load={load} onInterrupt={vi.fn()} />);
  await waitFor(() => expect(output()).toContain('WARN page 0'));
  expect(load).toHaveBeenCalledWith('log', 0, 999);
  expect(screen.queryByRole('button', { name: /earlier lines/ })).toBeNull();
  expect(screen.getByTitle('Severity: warn').textContent).toContain('WARN page 0');
  expect(screen.getByText('Failed promptly')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Interrupt' }));
  expect(screen.getByRole('textbox', { name: 'Why are you stopping Build?' })).toBeVisible();
});
