// @vitest-environment jsdom
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import limits from '../../../../contract/fixtures/space-agent-limits.json';
import { SpaceAgent, type SpaceAgentProps } from './SpaceAgent';
import type { SpaceAgentAsk } from '../lib/wire.generated';

const context = { scope: 'revision-a', space: 'space-a', agent: 'opaque-target', audience: [{ id: 'a', label: 'Owner role' }, { id: 'b', label: 'Member role' }] };
const file = { scope: context.scope, message: Number.MAX_SAFE_INTEGER, label: 'Reviewed attachment' };
const body = '  <strong>Plain text</strong>  \n\n[Not a link](https://example.invalid)\n';
const member = { role: 'member', fileRequired: false, sent: false } as const;

function localPort() {
  return {
    ask: vi.fn(async (_request: SpaceAgentAsk) => {}),
  };
}

function deferred() {
  let resolve!: () => void;
  const promise = new Promise<void>(done => { resolve = done; });
  return { promise, resolve };
}

const address = () => screen.getByRole('button', { name: 'Address agent' });
const question = () => screen.getByRole('textbox', { name: 'Question for the agent' });
const send = () => screen.getByRole('button', { name: 'Send question' });

it('opts in before addressing and includes only an explicitly selected reviewed file', async () => {
  const port = localPort();
  const user = userEvent.setup();
  const view = render(<SpaceAgent {...member} context={{ ...context, agentLabel: 'Space agent' }} port={port} file={file} />);
  expect(screen.queryByRole('textbox')).not.toBeInTheDocument();
  expect(port.ask).not.toHaveBeenCalled();
  await user.click(address());
  expect(screen.getByText('Target: Space agent')).toBeVisible();
  expect(within(screen.getByRole('list', { name: 'Audience' })).getAllByRole('listitem').map(item => item.textContent))
    .toEqual(context.audience.map(member => member.label));
  const pick = screen.getByRole('checkbox', { name: 'Include reviewed file: Reviewed attachment' });
  expect(pick).not.toBeChecked();
  expect(pick).toHaveAttribute('data-slot', 'checkbox');
  expect(question()).toHaveAttribute('data-slot', 'textarea');
  expect(send()).toHaveAttribute('data-slot', 'button');
  await user.type(question(), '  Check the result.  ');
  await user.click(send());
  expect(port.ask).toHaveBeenNthCalledWith(1, {
    scope: context.scope, space: context.space, agent: context.agent, question: '  Check the result.  ',
  });
  expect(address()).toBeDisabled();
  const next = { ...context, scope: 'revision-b' };
  view.rerender(<SpaceAgent {...member} context={next} port={port} file={{ ...file, scope: next.scope }} />);
  await user.click(address());
  expect(question()).toHaveValue('');
  expect(send()).toBeDisabled();
  await user.type(question(), 'Check the attachment.');
  await user.click(screen.getByRole('checkbox'));
  await user.click(send());
  expect(port.ask).toHaveBeenNthCalledWith(2, {
    scope: next.scope, space: context.space, agent: context.agent, question: 'Check the attachment.', message: Number.MAX_SAFE_INTEGER,
  });
});

it('drops the draft on context changes and cannot apply an old outcome to the new view', async () => {
  const pending = deferred();
  const port = localPort();
  port.ask.mockReturnValueOnce(pending.promise);
  const user = userEvent.setup();
  const history: SpaceAgentProps['history'] = { scope: context.scope, entries: [{ kind: 'agent', id: 1, agent: context.agent, body }] };
  const view = render(<SpaceAgent {...member} context={context} port={port} file={file} history={history} />);
  await user.click(address());
  await user.type(question(), 'First question');
  await user.click(screen.getByRole('checkbox'));
  await user.click(send());
  expect(send()).toBeDisabled();
  fireEvent.submit(screen.getByRole('form', { name: 'Address agent' }));
  expect(port.ask).toHaveBeenCalledOnce();

  const next = { ...context, scope: 'revision-b', audience: [{ id: 'c', label: 'New audience' }] };
  view.rerender(<SpaceAgent {...member} context={next} port={port} file={file} history={history} />);
  expect(screen.queryByRole('list', { name: 'Published agent history' })).not.toBeInTheDocument();
  expect(screen.queryByRole('textbox')).not.toBeInTheDocument();
  await user.click(address());
  expect(question()).toHaveValue('');
  expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
  await user.type(question(), 'Current draft');
  await act(async () => pending.resolve());
  expect(question()).toHaveValue('Current draft');
  expect(screen.queryByRole('status')).not.toBeInTheDocument();
});

it('requires new opt-in for a replacement file and locks an unconfirmed question', async () => {
  const port = localPort();
  port.ask.mockRejectedValueOnce(new Error('Unconfirmed'));
  const user = userEvent.setup();
  const view = render(<SpaceAgent {...member} context={context} port={port} file={file} />);
  await user.click(address());
  await user.type(question(), 'Old draft');
  await user.click(screen.getByRole('checkbox'));
  view.rerender(<SpaceAgent {...member} context={context} port={port} file={{ ...file, message: 1, label: 'Replacement' }} />);
  expect(screen.getByRole('checkbox', { name: 'Include reviewed file: Replacement' })).not.toBeChecked();
  expect(question()).toHaveValue('');
  await user.type(question(), 'New draft');
  await user.click(send());
  expect(screen.getByRole('status')).toHaveTextContent('Question outcome not confirmed');
  expect(send()).toBeDisabled();
  fireEvent.submit(screen.getByRole('form', { name: 'Address agent' }));
  expect(port.ask).toHaveBeenCalledOnce();
  expect(port.ask.mock.calls[0]?.[0]).not.toHaveProperty('message');
});


it.each([0, -1, 1.5, Number.MAX_SAFE_INTEGER + 1, Infinity, NaN])('does not offer an invalid message ID (%s)', async message => {
  const port = localPort();
  render(<SpaceAgent {...member} context={context} port={port} file={{ ...file, message }} />);
  await userEvent.setup().click(address());
  expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
});

it('applies the shared scalar and whitespace limits in the question form', async () => {
  const port = localPort();
  const user = userEvent.setup();
  const view = render(<SpaceAgent {...member} context={context} port={port} />);
  for (const [index, { text, repeat, valid }] of limits.questions.entries()) {
    const next = { ...context, scope: `revision-${index}` };
    view.rerender(<SpaceAgent {...member} context={next} port={port} />);
    await user.click(address());
    expect(question()).not.toHaveAttribute('maxlength');
    const value = text.repeat(repeat);
    fireEvent.change(question(), { target: { value } });
    expect(send()).toHaveProperty('disabled', !valid);
    if (valid) {
      await user.click(send());
      expect(port.ask).toHaveBeenCalledExactlyOnceWith({
        scope: next.scope, space: context.space, agent: context.agent, question: value,
      });
      port.ask.mockClear();
    } else {
      fireEvent.submit(screen.getByRole('form', { name: 'Address agent' }));
      expect(port.ask).not.toHaveBeenCalled();
    }
  }
});

it('renders only published history for the owner and filters it to the current target', () => {
  const history: SpaceAgentProps['history'] = { scope: context.scope, entries: [
    { kind: 'agent', id: 1, agent: context.agent, body, files: [{ name: 'report.txt', media_type: 'text/plain', size: 1 }] },
    { kind: 'agent', id: 2, agent: 'Space agent', body: 'Other agent reply' },
    { kind: 'agent', id: 0, agent: context.agent, body: 'Invalid message' },
  ] };
  const view = render(<SpaceAgent role="owner" context={{ ...context, agentLabel: 'Space agent' }} history={history} />);
  expect(screen.getByText('Target: Space agent')).toBeVisible();
  expect(screen.queryByRole('button')).not.toBeInTheDocument();
  const items = within(screen.getByRole('list', { name: 'Published agent history' })).getAllByRole('listitem');
  expect(screen.getByRole('list', { name: 'Reply attachments' })).toHaveTextContent('report.txt · text/plain · 1 byte');
  expect(items).toHaveLength(2);
  expect(within(items[0]!).getByText('Published agent reply')).toBeVisible();
  expect(within(items[0]!).getByText(/Plain text/).textContent).toBe(body);
  expect(screen.queryByText('Other agent reply')).not.toBeInTheDocument();
  expect(screen.queryByText(context.agent)).not.toBeInTheDocument();
  expect(screen.queryByRole('link')).not.toBeInTheDocument();
  view.rerender(<SpaceAgent role="owner" context={{ ...context, scope: 'revision-b' }} history={history} />);
  expect(screen.queryByRole('list', { name: 'Published agent history' })).not.toBeInTheDocument();
});
