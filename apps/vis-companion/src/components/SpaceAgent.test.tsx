// @vitest-environment jsdom
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import limits from '../../../../contract/fixtures/space-agent-limits.json';
import {
  SpaceAgent, type SpaceAgentAsk, type SpaceAgentDecision, type SpaceAgentProps, type SpaceAgentReview,
} from './SpaceAgent';

const context = { scope: 'revision-a', space: 'space-a', agent: 'opaque-target', audience: [{ id: 'a', label: 'Owner role' }, { id: 'b', label: 'Member role' }] };
const file = { scope: context.scope, message: Number.MAX_SAFE_INTEGER, label: 'Reviewed attachment' };
const body = '  <strong>Plain text</strong>  \n\n[Not a link](https://example.invalid)\n';
const review: SpaceAgentReview = { ...context, ticket: 'ticket-a', body };

function localPort() {
  return {
    ask: vi.fn(async (_request: SpaceAgentAsk) => {}),
    decide: vi.fn(async (_request: SpaceAgentDecision) => {}),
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
const approve = () => screen.getByRole('button', { name: 'Approve publication' });
const reject = () => screen.getByRole('button', { name: 'Reject reply' });

it('opts in before addressing and includes only an explicitly selected reviewed file', async () => {
  const port = localPort();
  const user = userEvent.setup();
  render(<SpaceAgent context={{ ...context, agentLabel: 'Review agent' }} port={port} file={file} />);
  expect(screen.queryByRole('textbox')).not.toBeInTheDocument();
  expect(port.ask).not.toHaveBeenCalled();
  await user.click(address());
  expect(screen.getByText('Target: Review agent')).toBeVisible();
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
  await user.click(address());
  expect(question()).toHaveValue('');
  expect(send()).toBeDisabled();
  await user.type(question(), 'Check the attachment.');
  await user.click(screen.getByRole('checkbox'));
  await user.click(send());
  expect(port.ask).toHaveBeenNthCalledWith(2, {
    scope: context.scope, space: context.space, agent: context.agent, question: 'Check the attachment.', message: Number.MAX_SAFE_INTEGER,
  });
  expect(port.decide).not.toHaveBeenCalled();
});

it('drops the draft on context changes and cannot apply an old outcome to the new view', async () => {
  const pending = deferred();
  const port = localPort();
  port.ask.mockReturnValueOnce(pending.promise);
  const user = userEvent.setup();
  const history: SpaceAgentProps['history'] = { scope: context.scope, entries: [{ kind: 'agent', id: 1, agent: context.agent, body }] };
  const view = render(<SpaceAgent context={context} port={port} file={file} ownerReview={review} history={history} />);
  await user.click(address());
  await user.type(question(), 'First question');
  await user.click(screen.getByRole('checkbox'));
  await user.click(send());
  expect(send()).toBeDisabled();
  fireEvent.submit(screen.getByRole('form', { name: 'Address agent' }));
  expect(port.ask).toHaveBeenCalledOnce();

  const next = { ...context, scope: 'revision-b', audience: [{ id: 'c', label: 'New audience' }] };
  view.rerender(<SpaceAgent context={next} port={port} file={file} ownerReview={review} history={history} />);
  expect(screen.queryByRole('region', { name: 'Owner review' })).not.toBeInTheDocument();
  expect(screen.queryByRole('list', { name: 'Approved agent history' })).not.toBeInTheDocument();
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
  const view = render(<SpaceAgent context={context} port={port} file={file} />);
  await user.click(address());
  await user.type(question(), 'Old draft');
  await user.click(screen.getByRole('checkbox'));
  view.rerender(<SpaceAgent context={context} port={port} file={{ ...file, message: 1, label: 'Replacement' }} />);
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

it.each(['approve', 'reject'] as const)('records %s once for the exact review and does not synthesize history', async decision => {
  const pending = deferred();
  const port = localPort();
  port.decide.mockReturnValueOnce(pending.promise);
  const user = userEvent.setup();
  const view = render(<SpaceAgent context={context} port={port} ownerReview={review} />);
  const panel = within(screen.getByRole('region', { name: 'Owner review' }));
  expect(panel.getByRole('group', { name: 'Exact reply text' }).textContent).toBe(body);
  expect(panel.queryByRole('link')).not.toBeInTheDocument();
  expect(panel.getAllByRole('listitem').map(item => item.textContent)).toEqual(context.audience.map(member => member.label));
  await user.click(decision === 'approve' ? approve() : reject());
  expect(approve()).toBeDisabled();
  expect(reject()).toBeDisabled();
  await user.click(approve());
  await user.click(reject());
  expect(port.decide).toHaveBeenCalledExactlyOnceWith({ scope: context.scope, space: context.space, ticket: review.ticket, decision });
  await act(async () => pending.resolve());
  expect(screen.getByRole('status')).toHaveTextContent('Decision accepted.');
  expect(screen.queryByRole('list', { name: 'Approved agent history' })).not.toBeInTheDocument();
  // The ticket stays consumed if the authority temporarily removes and restores it.
  view.rerender(<SpaceAgent context={context} port={port} />);
  view.rerender(<SpaceAgent context={context} port={port} ownerReview={review} />);
  expect(approve()).toBeDisabled();
  expect(reject()).toBeDisabled();
});

it('locks an unconfirmed decision and does not show a review for another audience', async () => {
  const port = localPort();
  port.decide.mockRejectedValueOnce(new Error('Unconfirmed'));
  const user = userEvent.setup();
  const view = render(<SpaceAgent context={context} port={port} ownerReview={{ ...review, audience: context.audience.map(member => ({ ...member, id: `other-${member.id}` })) }} />);
  expect(screen.queryByRole('region', { name: 'Owner review' })).not.toBeInTheDocument();
  view.rerender(<SpaceAgent context={context} port={port} ownerReview={review} />);
  await user.click(reject());
  expect(screen.getByRole('status')).toHaveTextContent('Decision outcome not confirmed');
  expect(approve()).toBeDisabled();
  expect(reject()).toBeDisabled();
  await user.click(approve());
  expect(port.decide).toHaveBeenCalledOnce();
});

it.each([0, -1, 1.5, Number.MAX_SAFE_INTEGER + 1, Infinity, NaN])('does not offer an invalid message ID (%s)', async message => {
  const port = localPort();
  render(<SpaceAgent context={context} port={port} file={{ ...file, message }} />);
  await userEvent.setup().click(address());
  expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
});

it('applies the shared scalar and whitespace limits in the question form', async () => {
  const port = localPort();
  const user = userEvent.setup();
  render(<SpaceAgent context={context} port={port} />);
  await user.click(address());
  expect(question()).not.toHaveAttribute('maxlength');
  for (const { text, repeat, valid } of limits.questions) {
    const value = text.repeat(repeat);
    fireEvent.change(question(), { target: { value } });
    expect(send()).toHaveProperty('disabled', !valid);
    if (valid) {
      await user.click(send());
      expect(port.ask).toHaveBeenCalledExactlyOnceWith({
        scope: context.scope, space: context.space, agent: context.agent, question: value,
      });
      port.ask.mockClear();
      await user.click(address());
    } else {
      fireEvent.submit(screen.getByRole('form', { name: 'Address agent' }));
      expect(port.ask).not.toHaveBeenCalled();
    }
  }
});

it('renders approved history only for the target ID in the current-scope snapshot', () => {
  const port = localPort();
  const history: SpaceAgentProps['history'] = { scope: context.scope, entries: [
    { kind: 'agent', id: 1, agent: context.agent, body },
    { kind: 'agent', id: 2, agent: 'Review agent', body: 'Other agent reply' },
    { kind: 'agent', id: 0, agent: context.agent, body: 'Invalid message' },
  ] };
  render(<SpaceAgent context={{ ...context, agentLabel: 'Review agent' }} port={port} history={history} />);
  expect(screen.getByText('Target: Review agent')).toBeVisible();
  const items = within(screen.getByRole('list', { name: 'Approved agent history' })).getAllByRole('listitem');
  expect(items).toHaveLength(1);
  expect(within(items[0]!).getByText('Approved agent reply')).toBeVisible();
  expect(within(items[0]!).getByText(/Plain text/).textContent).toBe(body);
  expect(screen.queryByText('Other agent reply')).not.toBeInTheDocument();
  expect(screen.queryByText(context.agent)).not.toBeInTheDocument();
  expect(screen.queryByRole('link')).not.toBeInTheDocument();
});
