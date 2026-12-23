// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { personalWorkspace } from '../lib/personal-workspace';
import { PersonalWorkspace } from './PersonalWorkspace';

afterEach(() => { cleanup(); vi.restoreAllMocks(); });

const turnId = (index: number) => 'aa22aa22-3333-4444-8555-' + String(index).padStart(12, '0');
const first = { id: '22222222-3333-4444-8555-666666666666', title: 'Private plans' };
const second = { id: '33333333-4444-4555-8666-777777777777', title: null };
const base = { name: 'Personal', id: '11111111-2222-4333-8444-555555555555', sessions: [first, second], count: 2 };
const member = { person: 'Bob', role: 'Member', surface: 'Browser', human: Array(32).fill(17) };
const management = { person: 'Bob', project: 'Analytics', createManaged: true };

function login(data: unknown, owner = false, exchange = vi.fn(), signal = new AbortController().signal) {
  return personalWorkspace(data, { role: owner ? 'Owner' : 'Member', signal, exchange });
}

it('lists only the current private session titles in gateway order without exposing IDs', () => {
  const view = render(<PersonalWorkspace workspace={login(base, true)} />);
  const rail = () => screen.getByRole('navigation', { name: 'Sessions' });
  const list = () => within(rail()).getByRole('list', { name: 'Personal sessions' });
  const titles = () => within(list()).getAllByRole('listitem').map(row => row.textContent);
  expect(titles()).toEqual(['Private plans', 'Untitled session']);
  for (const { id } of base.sessions) expect(list().outerHTML).not.toContain(id);
  view.rerender(<PersonalWorkspace workspace={login({ ...base, sessions: [second], count: 1 })} />);
  expect(titles()).toEqual(['Untitled session']);
  expect(screen.queryByText(first.title)).toBeNull();
});

it('shows a newly created session and clears the list when access is denied', async () => {
  const exchange = vi.fn().mockResolvedValueOnce({ ...base, sessions: [second], count: 1 })
    .mockRejectedValueOnce(new Error('Denied'));
  render(<PersonalWorkspace workspace={login({ ...base, sessions: [], count: 0 }, false, exchange)} />);
  const add = () => fireEvent.click(screen.getByRole('button', { name: 'New session on Personal' }));
  expect(screen.queryByRole('listitem')).toBeNull();
  add();
  expect(await screen.findByText('Untitled session')).toBeVisible();
  add();
  await screen.findByText('Session unavailable');
  expect(screen.queryByRole('list', { name: 'Personal sessions' })).toBeNull();
  expect(screen.queryByText('Untitled session')).toBeNull();
});

it('binds history to the listed session, project and current login', async () => {
  const controller = new AbortController();
  const pair = { turn_id: turnId(1), question: 'Private note', answer: 'Only you can see this' };
  const reply = { project: base.id, session: first.id, title: first.title, messages: [pair] };
  const exchange = vi.fn().mockResolvedValue(reply);
  const page = login(base, false, exchange, controller.signal);
  await expect(page.open!(base.id)).rejects.toThrow();
  expect(exchange).not.toHaveBeenCalled();
  await expect(page.open!(first.id)).resolves.toEqual({ title: first.title, messages: [pair] });
  expect(exchange).toHaveBeenCalledWith({ history: first.id, project: base.id });
  for (const extra of [{ session: second.id }, { project: second.id }, { model: 'secret' },
    { title: 1 }, { messages: [null] }, { messages: Array.from({ length: 21 }, (_, i) => ({ ...pair, turn_id: turnId(i) })) }, { messages: ['Private note'] },
    { messages: [pair, { ...pair, answer: null }] }, { messages: [{ ...pair, turn_id: '' }] },
    { messages: [{ ...pair, turn_id: 'invalid' }] }, { messages: [{ question: 'Missing ID', answer: null }] },
    { messages: [{ turn_id: turnId(1), question: 'Private note' }] }, { messages: [{ ...pair, answer: 42 }] },
    { messages: [{ ...pair, question: null }] }, { messages: [{ ...pair, provider: 'secret' }] },
    { messages: [{ ...pair, answer: 'a'.repeat(4097) }] }, { messages: [{ ...pair, question: 'a'.repeat(4097) }] }]) {
    exchange.mockResolvedValueOnce({ ...reply, ...extra });
    await expect(page.open!(first.id)).rejects.toThrow();
  }
  const messages = Array.from({ length: 20 }, (_, i) => ({ turn_id: turnId(i), question: '🪐'.repeat(4096), answer: null }));
  exchange.mockResolvedValueOnce({ ...reply, messages });
  await expect(page.open!(first.id)).resolves.toEqual({ title: first.title, messages });
  const pending = page.open!(first.id);
  controller.abort();
  await expect(pending).rejects.toThrow();
  await expect(page.open!(first.id)).rejects.toThrow();
});

const press = (name: string) => fireEvent.click(screen.getByRole('button', { name }));
const historyRegion = () => screen.findByRole('region', { name: 'Session history' });

it('opens only the selected session as plain text and preserves the private draft on return', async () => {
  const message = '<img src="private"> **Hello**';
  const answer = '<a href="secret">Answer</a> ![image](https://example.invalid/pixel) [click](javascript:alert(1))';
  const fetch = vi.spyOn(globalThis, 'fetch').mockRejectedValue(new Error('Unexpected request'));
  const open = vi.fn().mockResolvedValueOnce({ title: 'Updated plans', messages: [
    { turn_id: turnId(1), question: message, answer }, { turn_id: turnId(2), question: 'Second message', answer: null },
  ] })
    .mockResolvedValueOnce({ title: null, messages: [] });
  render(<PersonalWorkspace workspace={{ ...login({ ...base, recipient: 'Alice' }), open }} />);
  press('Attach');
  press('Markdown');
  fireEvent.change(screen.getByRole('textbox', { name: 'Markdown' }), { target: { value: 'Unsent' } });
  press(first.title);
  const history = within(await historyRegion());
  expect(open).toHaveBeenCalledExactlyOnceWith(first.id);
  expect(history.getByRole('heading', { name: 'Updated plans' })).toBeVisible();
  const [firstTurn, secondTurn] = history.getAllByRole('listitem');
  expect(firstTurn.querySelector('[data-turn-id]')).toHaveAttribute('data-turn-id', turnId(1));
  expect(secondTurn.querySelector('[data-turn-id]')).toHaveAttribute('data-turn-id', turnId(2));
  expect(firstTurn.querySelector('[data-search-side="reply"]')).toHaveTextContent(answer);
  expect(secondTurn.querySelector('[data-search-side="reply"]')).toBeNull();
  expect(fetch).not.toHaveBeenCalled();
  expect(within(firstTurn).getByText('You')).toBeVisible();
  expect(within(firstTurn).getByText(message)).toBeVisible();
  expect(within(firstTurn).getByText('Vis')).toBeVisible();
  expect(within(firstTurn).getByText(answer)).toBeVisible();
  expect(within(secondTurn).getByText('You')).toBeVisible();
  expect(within(secondTurn).getByText('Second message')).toBeVisible();
  expect(within(secondTurn).queryByText('Vis')).toBeNull();
  expect(history.queryByRole('link')).toBeNull();
  expect(history.queryByRole('img')).toBeNull();
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(screen.queryByRole('list', { name: 'Personal sessions' })).toBeNull();
  press('Back to Personal');
  expect(screen.getByRole('textbox', { name: 'Markdown' })).toHaveValue('Unsent');
  expect(screen.queryByText(message)).toBeNull();
  press('Untitled session');
  const empty = within(await historyRegion());
  expect(open).toHaveBeenLastCalledWith(second.id);
  expect(empty.getByRole('heading', { name: 'Untitled session' })).toBeVisible();
  expect(empty.getByText('No messages yet')).toBeVisible();
});

it('clears the workspace and session IDs when history access is denied', async () => {
  const onChange = vi.fn();
  const open = vi.fn().mockRejectedValue(new Error('Sensitive details'));
  render(<PersonalWorkspace workspace={{ ...login(base), open }} onChange={onChange} />);
  press(first.title);
  await screen.findByText('Session unavailable');
  expect(onChange).toHaveBeenCalledExactlyOnceWith(null);
  expect(screen.queryByText(/Private plans|Sensitive details|Personal/)).toBeNull();
});

it.each(['create', 'open'])('serializes session actions during %s and ignores late replies on login change', async action => {
  const page = login(base);
  let finish!: () => void;
  const pending = new Promise<void>(resolve => { finish = resolve; });
  const open = vi.fn(async () => { await pending; return { title: first.title, messages: [{ turn_id: turnId(3), question: 'Private message', answer: null }] }; });
  const create = vi.fn(async () => { await pending; return page; });
  const onChange = vi.fn();
  const view = render(<PersonalWorkspace workspace={{ ...page, open, create }} onChange={onChange} />);
  const add = 'New session on Personal';
  press(action === 'create' ? add : first.title);
  press(add);
  press(first.title);
  press('Untitled session');
  expect(open).toHaveBeenCalledTimes(action === 'open' ? 1 : 0);
  expect(create).toHaveBeenCalledTimes(action === 'create' ? 1 : 0);
  view.rerender(<PersonalWorkspace workspace={login({ ...base, sessions: [], count: 0 })} onChange={onChange} />);
  await act(async () => finish());
  expect(screen.queryByText(/Private plans|Private message/)).toBeNull();
  expect(screen.queryByRole('region', { name: 'Session history' })).toBeNull();
  expect(onChange).not.toHaveBeenCalled();
});

it('uses granted actions independently of how many sessions are open', () => {
  const view = render(<PersonalWorkspace workspace={login({ ...base, recipient: 'Alice' })} />);
  expect(screen.getByText('Check shared projects')).toBeTruthy();
  expect(screen.queryByText('New private project')).toBeNull();
  view.rerender(<PersonalWorkspace workspace={login({ ...base, management }, true)} />);
  expect(screen.getByText('New private project')).toBeTruthy();
  expect(screen.queryByText('Check shared projects')).toBeNull();
});

it.each([
  { management }, { member }, { recipient: 'Alice', member }, { sessions: [first, { ...first, title: 'Other title' }] },
  { sessions: [first.id, second.id] }, { sessions: [first, { ...second, title: 42 }] },
  { sessions: [first, { ...second, path: '/private' }] },
  { count: 1 }, { id: '' }, { name: 'Analytics' }, { path: '/private' },
])('rejects invalid member pages and unexpected authority %j', extra => {
  expect(() => login({ ...base, ...extra })).toThrow();
});

it('confirms only the reviewed identity and aborts on disconnect', async () => {
  const controller = new AbortController();
  const exchange = vi.fn().mockResolvedValue(true);
  const target = { ...member, human: [...member.human] };
  const page = login({ ...base, member: target }, true, exchange, controller.signal);
  target.human[0] = 18;
  render(<PersonalWorkspace workspace={page} />);
  expect(screen.queryByRole('button', { name: 'Remove access' })).toBeNull();
  press('People');
  fireEvent.click(screen.getByText('Remove access'));
  fireEvent.click(screen.getByText('Confirm removal'));
  await screen.findByText('Bob removed');
  expect(exchange.mock.calls).toEqual([[{ remove: member.human }]]);
  act(() => controller.abort());
  expect(screen.queryByText('Bob removed')).toBeNull();
  expect(screen.queryByText('Personal')).toBeNull();
});

it('does not apply an update from another project or a closed login', async () => {
  const controller = new AbortController();
  const exchange = vi.fn().mockResolvedValueOnce({ ...base, id: '22222222-3333-4444-8555-666666666666' });
  const page = login(base, false, exchange, controller.signal);
  await expect(page.create!()).rejects.toThrow();
  controller.abort();
  await expect(page.create!()).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(1);
});

it.each([[], [255], Array(32).fill(-1), Array(32).fill(256), Array(32).fill('1')].map(human => ({ human })))('rejects malformed identities', ({ human }) => {
  expect(() => login({ ...base, member: { ...member, human } }, true)).toThrow();
});

it('drops a pending session update when the user changes', async () => {
  let finish!: (value: unknown) => void;
  const exchange = vi.fn(() => new Promise(resolve => { finish = resolve; }));
  const onChange = vi.fn();
  const view = render(<PersonalWorkspace workspace={login(base, false, exchange)} onChange={onChange} />);
  const button = screen.getByRole('button', { name: 'New session on Personal' });
  fireEvent.click(button);
  fireEvent.click(button);
  expect(exchange).toHaveBeenCalledTimes(1);
  view.rerender(<PersonalWorkspace workspace={login({ ...base, management }, true)} onChange={onChange} />);
  await act(async () => finish({ ...base, recipient: 'Alice' }));
  expect(onChange).not.toHaveBeenCalled();
  expect(screen.getByText('New private project')).toBeTruthy();
});

const operator = { ...base, management, hostFolders: true };
const chooseHost = () => fireEvent.click(screen.getByRole('button', { name: 'Choose host folder' }));

it('only offers host folders on an explicitly approved owner device', () => {
  const view = render(<PersonalWorkspace workspace={login({ ...base, management }, true)} />);
  expect(screen.queryByText('Choose host folder')).toBeNull();
  expect(() => login(operator, false)).toThrow();
  expect(() => login({ ...base, management: { ...management, hostFolders: 'true' } }, true)).toThrow();
  view.rerender(<PersonalWorkspace workspace={login({ ...base, recipient: 'Alice' })} />);
  expect(screen.queryByText('Choose host folder')).toBeNull();
});

it('allows an owner to choose a folder alongside member removal without project management', async () => {
  const exchange = vi.fn().mockResolvedValueOnce({ folders: ['Reports'] }).mockResolvedValueOnce(true);
  render(<PersonalWorkspace workspace={login({ ...base, member, hostFolders: true }, true, exchange)} />);
  press('People');
  expect(screen.getByText('Remove access')).toBeVisible();
  expect(screen.queryByText('New private project')).toBeNull();
  expect(exchange).not.toHaveBeenCalled();
  chooseHost();
  fireEvent.click(await screen.findByRole('button', { name: /^Reports\// }));
  fireEvent.click(await screen.findByRole('button', { name: 'Use folder /Reports' }));
  await screen.findByText('Selected Reports');
  expect(screen.getByText('Remove access')).toBeEnabled();
  expect(exchange.mock.calls).toEqual([[{ hostFolders: true }], [{ chooseFolder: 'Reports' }]]);
});

it('offers a standalone folder picker only with explicit owner approval', () => {
  const view = render(<PersonalWorkspace workspace={login({ ...base, hostFolders: true }, true)} />);
  expect(screen.getByText('Choose host folder')).toBeVisible();
  expect(screen.queryByText('Remove access')).toBeNull();
  view.rerender(<PersonalWorkspace workspace={login({ ...base, hostFolders: false }, true)} />);
  expect(screen.queryByText('Choose host folder')).toBeNull();
  for (const hostFolders of [true, false]) {
    expect(() => login({ ...base, hostFolders })).toThrow();
    expect(() => login({ ...operator, management: { ...management, hostFolders } }, true)).toThrow();
    expect(() => personalWorkspace({ guest: true, hostFolders }, {
      role: 'Guest', signal: new AbortController().signal, exchange: vi.fn(),
    })).toThrow();
  }
  for (const hostFolders of [null, undefined, 'true', 1, {}]) {
    expect(() => login({ ...base, hostFolders }, true)).toThrow();
  }
});

it('filters only approved names and confirms one folder without reading host paths or creating directories', async () => {
  const exchange = vi.fn().mockResolvedValueOnce({ folders: ['Reports', 'Data'] }).mockResolvedValueOnce(true);
  render(<PersonalWorkspace workspace={login(operator, true, exchange)} />);
  expect(exchange).not.toHaveBeenCalled();
  chooseHost();
  await screen.findByRole('button', { name: /^Reports\// });
  expect(screen.getByRole('dialog', { name: 'Choose folder on Host' })).toBeVisible();
  expect(screen.getByRole('button', { name: /^Use folder/ })).toBeDisabled();
  const field = screen.getByRole('textbox', { name: 'Filter folders' });
  fireEvent.change(field, { target: { value: '/private/' } });
  fireEvent.keyDown(field, { key: 'Enter' });
  expect(screen.queryByRole('button', { name: /^Create folder/ })).toBeNull();
  expect(screen.queryByRole('button', { name: /^Reports\// })).toBeNull();
  fireEvent.change(field, { target: { value: 'rep' } });
  fireEvent.click(screen.getByRole('button', { name: /^Reports\// }));
  const use = await screen.findByRole('button', { name: 'Use folder /Reports' });
  expect(screen.queryByRole('button', { name: /^Data\// })).toBeNull();
  expect(exchange).toHaveBeenCalledExactlyOnceWith({ hostFolders: true });
  fireEvent.click(use);
  await screen.findByText('Selected Reports');
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(exchange.mock.calls).toEqual([[{ hostFolders: true }], [{ chooseFolder: 'Reports' }]]);
});

it('drops an owner folder confirmation that arrives after switching to a member', async () => {
  let finish!: (value: boolean) => void;
  const pending = new Promise<boolean>(resolve => { finish = resolve; });
  const exchange = vi.fn().mockResolvedValueOnce({ folders: ['Reports'] }).mockReturnValueOnce(pending);
  const view = render(<PersonalWorkspace workspace={login(operator, true, exchange)} />);
  chooseHost();
  fireEvent.click(await screen.findByRole('button', { name: /^Reports\// }));
  fireEvent.click(await screen.findByRole('button', { name: 'Use folder /Reports' }));
  await waitFor(() => expect(exchange).toHaveBeenNthCalledWith(2, { chooseFolder: 'Reports' }));

  const memberExchange = vi.fn();
  view.rerender(<PersonalWorkspace workspace={login({ ...base, recipient: 'Alice' }, false, memberExchange)} />);
  await act(async () => finish(true));
  expect(screen.getByText('Check shared projects')).toBeVisible();
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(screen.queryByText(/Reports|Choose host folder|Host folders unavailable/)).toBeNull();
  expect(memberExchange).not.toHaveBeenCalled();
  expect(exchange).toHaveBeenCalledTimes(2);
});

it('drops denied choices and reopens with a fresh listing', async () => {
  const exchange = vi.fn().mockResolvedValueOnce({ folders: ['Reports'] }).mockResolvedValueOnce(false)
    .mockResolvedValueOnce({ folders: ['Data'] });
  render(<PersonalWorkspace workspace={login(operator, true, exchange)} />);
  chooseHost();
  fireEvent.click(await screen.findByRole('button', { name: /^Reports\// }));
  fireEvent.click(await screen.findByRole('button', { name: 'Use folder /Reports' }));
  await screen.findByText('Host folders unavailable');
  expect(screen.queryByText(/Reports/)).toBeNull();
  chooseHost();
  await screen.findByRole('button', { name: /^Data\// });
  expect(screen.queryByText(/Reports/)).toBeNull();
  fireEvent.keyDown(window, { key: 'Escape' });
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(exchange).toHaveBeenCalledTimes(3);
});

it.each(['..', '/private', 'a/b', 'C:\\b', 'a\u202eb', 'x\nb'])('hides malformed listings with %j', async name => {
  const exchange = vi.fn().mockResolvedValue({ folders: ['Reports', name] });
  render(<PersonalWorkspace workspace={login(operator, true, exchange)} />);
  chooseHost();
  await screen.findByText('Host folders unavailable');
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(screen.queryByText(/Reports|\/private/)).toBeNull();
});

it('never presents a late listing after disconnect or sends duplicate requests', async () => {
  let finish!: (value: unknown) => void;
  const controller = new AbortController();
  const exchange = vi.fn(() => new Promise(resolve => { finish = resolve; }));
  render(<PersonalWorkspace workspace={login(operator, true, exchange, controller.signal)} />);
  chooseHost();
  chooseHost();
  act(() => controller.abort());
  await act(async () => finish({ folders: ['Reports'] }));
  expect(screen.queryByText(/Reports/)).toBeNull();
  expect(exchange).toHaveBeenCalledTimes(1);
});

it('clears the last selection when host access is withdrawn before reopening', async () => {
  const exchange = vi.fn().mockResolvedValueOnce({ folders: ['Reports'] }).mockResolvedValueOnce(true)
    .mockResolvedValueOnce({ denied: true });
  render(<PersonalWorkspace workspace={login(operator, true, exchange)} />);
  chooseHost();
  fireEvent.click(await screen.findByRole('button', { name: /^Reports\// }));
  fireEvent.click(await screen.findByRole('button', { name: 'Use folder /Reports' }));
  await screen.findByText('Selected Reports');
  chooseHost();
  expect(screen.queryByText(/Reports/)).toBeNull();
  await screen.findByText('Host folders unavailable');
  expect(screen.queryByText(/Reports/)).toBeNull();
  expect(exchange.mock.calls).toEqual([[{ hostFolders: true }], [{ chooseFolder: 'Reports' }], [{ hostFolders: true }]]);
});

it('limits Guest to an explicit listing and clears it on denial', async () => {
  const signal = new AbortController().signal;
  const shared = { project: base.id, selection: 'a'.repeat(32), name: 'Analytics', owner: 'Alice', paths: ['report.md'] };
  const exchange = vi.fn().mockResolvedValueOnce({ shared: null }).mockResolvedValueOnce({ shared })
    .mockResolvedValueOnce({ denied: true });
  const guest = { role: 'Guest' as const, signal, exchange };
  expect(() => personalWorkspace(base, guest)).toThrow();
  expect(() => personalWorkspace({ guest: true, ...base }, guest)).toThrow();
  expect(() => login({ guest: true })).toThrow();
  const page = personalWorkspace({ guest: true }, guest);
  expect(page.create).toBeUndefined();
  expect(page.personal?.save).toBeUndefined();
  expect(page.personal?.council).toBeUndefined();
  render(<PersonalWorkspace workspace={page} />);
  expect(screen.queryByText(/Personal|Analytics/)).toBeNull();
  expect(screen.queryByRole('list', { name: 'Personal sessions' })).toBeNull();
  expect(screen.getAllByRole('button')).toHaveLength(1);
  fireEvent.click(screen.getByText('Check shared projects'));
  await screen.findByText('No shared projects');
  fireEvent.click(screen.getByText('Check shared projects'));
  fireEvent.click(await screen.findByText('Analytics / report.md'));
  await screen.findByText('Shared project access lost');
  expect(screen.queryByText(/Alice|Personal|Analytics/)).toBeNull();
  await expect(page.personal!.preview(shared.project, 'report.md', shared.selection)).rejects.toThrow();
  expect(exchange).toHaveBeenCalledTimes(3);
});

it('puts sharing beside the project and hides owner actions on a member login', () => {
  const view = render(<PersonalWorkspace workspace={login({ ...base, member }, true)} />);
  expect(screen.getByRole('button', { name: 'People' })).toBeVisible();
  view.rerender(<PersonalWorkspace workspace={login({ ...base, management }, true)} />);
  const rail = screen.getByRole('navigation', { name: 'Sessions' });
  expect(within(rail).getByRole('button', { name: 'Actions for Analytics' })).toBeVisible();
  press('Actions for Analytics');
  expect(screen.getByRole('menuitem', { name: 'Manage sharing' })).toBeVisible();
  view.rerender(<PersonalWorkspace workspace={login(base)} />);
  expect(screen.queryByRole('menu')).toBeNull();
  expect(screen.queryByText('Analytics')).toBeNull();
  expect(screen.queryByRole('button', { name: 'People' })).toBeNull();
});

it('drops an unconfirmed removal on collapse and never restores a removed member', async () => {
  const exchange = vi.fn().mockResolvedValue(true);
  render(<PersonalWorkspace workspace={login({ ...base, member }, true, exchange)} />);
  press('People');
  press('Remove access');
  press('People');
  press('People');
  expect(screen.queryByText('Confirm removal')).toBeNull();
  expect(exchange).not.toHaveBeenCalled();
  press('Remove access');
  press('Confirm removal');
  await screen.findByText('Bob removed');
  press('People');
  press('People');
  expect(screen.queryByText('Remove access')).toBeNull();
  expect(screen.getByText('Bob removed')).toBeVisible();
});
