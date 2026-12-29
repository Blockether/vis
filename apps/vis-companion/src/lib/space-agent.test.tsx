// @vitest-environment jsdom
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import fixture from '../../../../contract/fixtures/space-agent.json';
import limits from '../../../../contract/fixtures/space-agent-limits.json';
import { SpaceAgentPanel } from '../components/SpaceAgentPanel';
import { bindSpaceAgent, spaceAgentWire, type AuthenticatedSpaceAgentChannel, type SpaceAgentSnapshot } from './space-agent';

const { offer, ask, review, accepted, entry } = fixture;
const decide = { ...fixture.decide, decision: 'approve' as const };
const otherId = 'a'.repeat(64);
const otherSpace = `space:${'b'.repeat(32)}`;
const { message, ...memberBinding } = offer;
const { ticket, body, ...ownerBinding } = review;
const member = { role: 'member', binding: memberBinding, frame: offer, entries: [entry] } as const;
const owner = { role: 'owner', binding: ownerBinding, frame: review } as const;

function local(initial: SpaceAgentSnapshot | null, ack: unknown = accepted) {
  let snapshot = initial;
  const listeners = new Set<() => void>();
  const channel = {
    current: () => snapshot,
    subscribe(listener: () => void) {
      listeners.add(listener);
      return () => { listeners.delete(listener); };
    },
    ask: vi.fn<AuthenticatedSpaceAgentChannel['ask']>().mockResolvedValue(ack),
    decide: vi.fn<AuthenticatedSpaceAgentChannel['decide']>().mockResolvedValue(ack),
  } satisfies AuthenticatedSpaceAgentChannel;
  return {
    channel,
    bind: () => bindSpaceAgent(channel, snapshot),
    update(next: SpaceAgentSnapshot | null) {
      snapshot = next;
      for (const listener of listeners) listener();
    },
  };
}

function requireView(connection: ReturnType<typeof local>) {
  const view = connection.bind();
  if (!view) throw new Error('Expected bound view');
  return view;
}

const labels = new Map([
  [offer.agent, 'Review agent'], [offer.audience[0], 'Owner role'], [offer.audience[1], 'Member role'],
]);
const file = { scope: offer.scope, space: offer.space, message, label: 'Reviewed note' };
const question = () => screen.getByRole('textbox', { name: 'Question for the agent' });
const send = () => screen.getByRole('button', { name: 'Send question' });
const address = () => screen.getByRole('button', { name: 'Address agent' });
const approve = () => screen.getByRole('button', { name: 'Approve publication' });
const reject = () => screen.getByRole('button', { name: 'Reject reply' });

it('validates every shared message and rejects extra keys even on acknowledgement and history', () => {
  for (const kind of Object.keys(spaceAgentWire) as (keyof typeof spaceAgentWire)[]) {
    expect(spaceAgentWire[kind](fixture[kind])).toBe(true);
    expect(spaceAgentWire[kind]({ ...fixture[kind], action: kind })).toBe(false);
  }
  expect(spaceAgentWire.offer(memberBinding)).toBe(true);
  expect(spaceAgentWire.offer({ ...offer, message: undefined })).toBe(false);
  expect(spaceAgentWire.review({ ...review, audience: ['a'.repeat(64)] })).toBe(false);
  expect(spaceAgentWire.review({ ...review, audience: [otherId, otherId] })).toBe(false);
  const sparseAudience = [...offer.audience];
  sparseAudience.length++;
  expect(spaceAgentWire.offer({ ...offer, audience: sparseAudience })).toBe(false);
  expect(spaceAgentWire.offer({ ...offer, scope: `${'a'.repeat(63)}\n` })).toBe(false);
  expect(spaceAgentWire.offer({ ...offer, space: `space:${'a'.repeat(31)}\n` })).toBe(false);
  expect(spaceAgentWire.review({ ...review, ticket: 'A'.repeat(64) })).toBe(false);
  expect(spaceAgentWire.decide({ ...decide, decision: 'publish' })).toBe(false);
  expect(spaceAgentWire.accepted({ ...accepted, accepted: false })).toBe(false);

  for (const id of [0, -1, 0.1, '1', Number.MAX_SAFE_INTEGER + 1]) {
    expect(spaceAgentWire.offer({ ...offer, message: id })).toBe(false);
    expect(spaceAgentWire.ask({ ...ask, message: id })).toBe(false);
    expect(spaceAgentWire.entry({ ...entry, id })).toBe(false);
  }
  expect(spaceAgentWire.entry({ ...entry, id: Number.MAX_SAFE_INTEGER })).toBe(true);
  expect(spaceAgentWire.ask({ ...ask, question: ' \t\n' })).toBe(false);
});

it.each(limits.questions)('matches the shared question limits for $repeat repetitions of $text', ({ text, repeat, valid }) => {
  expect(spaceAgentWire.ask({ ...ask, question: text.repeat(repeat) })).toBe(valid);
});

it.each(['\ud800', '\udc00', 'a\ud800b', '\udc00\ud800'])('rejects unpaired surrogates in questions (%j)', question => {
  expect(spaceAgentWire.ask({ ...ask, question })).toBe(false);
});

it('rejects empty review and history bodies without trimming them', () => {
  expect(spaceAgentWire.review({ ...review, body: limits.invalidBody })).toBe(false);
  expect(spaceAgentWire.entry({ ...entry, body: limits.invalidBody })).toBe(false);
  expect(spaceAgentWire.review({ ...review, body: ' ' })).toBe(true);
  expect(spaceAgentWire.entry({ ...entry, body: ' ' })).toBe(true);
});

it('binds only the authenticated role, target and ordered audience', () => {
  expect(local(null).bind()).toBeNull();
  for (const frame of [review, { ...offer, audience: [...offer.audience].reverse() }, { ...offer, agent: otherId },
    { ...offer, scope: otherId }, { ...offer, space: otherSpace }, { ...offer, audience: [...offer.audience, otherId] }]) {
    expect(local({ ...member, frame }).bind()).toBeNull();
  }
  expect(local({ ...owner, frame: offer }).bind()).toBeNull();
  expect(local({ ...owner, frame: { ...review, audience: review.audience.map(id => ({ id, label: 'Spoofed' })) } }).bind()).toBeNull();
});

it('validates calls and prevents duplicate sends across separate bindings', async () => {
  const connection = local(member);
  const first = requireView(connection).port;
  const second = requireView(connection).port;
  const { message: _, ...withoutFile } = ask;
  expect(_).toBe(message);
  await expect(first.ask(withoutFile)).rejects.toThrow();
  await expect(first.ask({ ...ask, message: message + 1 })).rejects.toThrow();
  await expect(first.ask({ ...ask, space: otherSpace })).rejects.toThrow();
  await expect(first.decide(decide)).rejects.toThrow();
  expect(connection.channel.ask).not.toHaveBeenCalled();
  expect(connection.channel.decide).not.toHaveBeenCalled();
  const result = first.ask(ask);
  await expect(second.ask(ask)).rejects.toThrow();
  await expect(result).resolves.toBeUndefined();
  expect(connection.channel.ask).toHaveBeenCalledExactlyOnceWith(ask, member);
});

it('supports a separate offer explicitly bound to no message', async () => {
  const { scope, space, agent, question } = ask;
  const frame = { ...memberBinding };
  const snapshot = { ...member, frame };
  const connection = local(snapshot);
  const view = requireView(connection);
  await expect(view.port.ask(ask)).rejects.toThrow();
  await expect(view.port.ask({ scope, space, agent, question })).resolves.toBeUndefined();
  expect(connection.channel.ask).toHaveBeenCalledExactlyOnceWith({ scope, space, agent, question }, snapshot);
});

it('fails closed for missing, stale or malformed acknowledgements without a retry', async () => {
  for (const ack of [null, { ...accepted, scope: otherId }, { ...accepted, space: otherSpace }, { ...accepted, extra: true }]) {
    const connection = local(member, ack);
    const view = requireView(connection);
    await expect(view.port.ask(ask)).rejects.toThrow();
    expect(view.sent()).toBe(true);
    await expect(requireView(connection).port.ask(ask)).rejects.toThrow();
    expect(connection.channel.ask).toHaveBeenCalledOnce();
  }
});

it('rejects a retired pin before sending and at acknowledgement time', async () => {
  const connection = local(member);
  const view = requireView(connection);
  const pending = view.port.ask(ask);
  connection.update(null);
  await expect(pending).rejects.toThrow();
  await expect(view.port.ask(ask)).rejects.toThrow();
  expect(bindSpaceAgent(connection.channel, member)).toBeNull();
  expect(connection.channel.ask).toHaveBeenCalledOnce();

  const reviewConnection = local(owner, { ...accepted, scope: review.scope });
  const reviewView = requireView(reviewConnection);
  reviewConnection.update({ ...owner, frame: { ...review, body: 'Updated reply.' } });
  await expect(reviewView.port.decide(decide)).rejects.toThrow();
  expect(reviewConnection.channel.decide).not.toHaveBeenCalled();
});

it('lets only the owner decide the exact current ticket, once', async () => {
  const connection = local(owner, { ...accepted, scope: review.scope });
  const view = requireView(connection);
  await expect(view.port.ask(ask)).rejects.toThrow();
  await expect(view.port.decide({ ...decide, ticket: otherId })).rejects.toThrow();
  await expect(view.port.decide({ ...decide, scope: offer.scope })).rejects.toThrow();
  expect(connection.channel.decide).not.toHaveBeenCalled();
  await expect(view.port.decide(decide)).resolves.toBeUndefined();
  const reject = { ...decide, decision: 'reject' as const };
  await expect(requireView(connection).port.decide(reject)).rejects.toThrow();
  expect(connection.channel.decide).toHaveBeenCalledExactlyOnceWith(decide, owner);
});

it('renders actual member controls and sends a bound file only after explicit selection', async () => {
  const user = userEvent.setup();
  const connection = local(member);
  render(<SpaceAgentPanel channel={connection.channel} labels={labels} file={file} />);
  expect(screen.queryByRole('textbox')).not.toBeInTheDocument();
  expect(screen.queryByRole('region', { name: 'Owner review' })).not.toBeInTheDocument();
  const history = screen.getByRole('list', { name: 'Approved agent history' });
  expect(within(history).getByText(entry.body)).toBeVisible();
  await user.click(address());
  expect(question()).toHaveAttribute('data-slot', 'textarea');
  const audience = screen.getByRole('list', { name: 'Audience' });
  expect(within(audience).getAllByRole('listitem').map(item => item.textContent)).toEqual(['Owner role', 'Member role']);
  const check = screen.getByRole('checkbox', { name: 'Include reviewed file: Reviewed note' });
  expect(check).not.toBeChecked();
  expect(check).toHaveAttribute('data-slot', 'checkbox');
  fireEvent.change(question(), { target: { value: ask.question } });
  expect(send()).toBeDisabled();
  fireEvent.submit(screen.getByRole('form', { name: 'Address agent' }));
  expect(connection.channel.ask).not.toHaveBeenCalled();
  await user.click(check);
  expect(send()).toBeEnabled();
  expect(send()).toHaveAttribute('data-slot', 'button');
  await user.click(send());
  expect(screen.getByRole('status')).toHaveTextContent('Question accepted.');
  expect(address()).toBeDisabled();
  expect(connection.channel.ask).toHaveBeenCalledExactlyOnceWith(ask, member);
});

it('cannot send a message-bound offer without a matching local file label', async () => {
  const user = userEvent.setup();
  const connection = local(member);
  const view = render(<SpaceAgentPanel channel={connection.channel} labels={labels} />);
  await user.click(address());
  fireEvent.change(question(), { target: { value: ask.question } });
  for (const mismatched of [undefined, { ...file, scope: otherId }, { ...file, space: otherSpace },
    { ...file, message: message + 1 }, { ...file, label: '' }]) {
    view.rerender(<SpaceAgentPanel channel={connection.channel} labels={labels} file={mismatched} />);
    expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
    expect(send()).toBeDisabled();
    fireEvent.submit(screen.getByRole('form', { name: 'Address agent' }));
  }
  expect(connection.channel.ask).not.toHaveBeenCalled();
});

it('renders the exact owner review and no asking control, then locks both decisions', async () => {
  const user = userEvent.setup();
  const connection = local(owner, { ...accepted, scope: review.scope });
  render(<SpaceAgentPanel channel={connection.channel} labels={labels} />);
  expect(screen.queryByRole('button', { name: 'Address agent' })).not.toBeInTheDocument();
  expect(screen.getByRole('group', { name: 'Exact reply text' }).textContent).toBe(body);
  expect(screen.getByText('Owner role')).toBeVisible();
  expect(screen.getByText('Member role')).toBeVisible();
  expect(approve()).toBeEnabled();
  expect(reject()).toBeEnabled();
  await user.click(approve());
  expect(screen.getByRole('status')).toHaveTextContent('Decision accepted.');
  expect(approve()).toBeDisabled();
  expect(reject()).toBeDisabled();
  expect(connection.channel.decide).toHaveBeenCalledExactlyOnceWith(decide, owner);
  expect(connection.channel.ask).not.toHaveBeenCalled();
});

it('clears member drafts and history when the authenticated snapshot changes', async () => {
  const user = userEvent.setup();
  const connection = local(member);
  render(<SpaceAgentPanel channel={connection.channel} labels={labels} file={file} />);
  await user.click(address());
  fireEvent.change(question(), { target: { value: ask.question } });
  const nextBinding = { ...memberBinding, scope: otherId };
  act(() => connection.update({ role: 'member', binding: nextBinding, frame: nextBinding }));
  expect(screen.queryByRole('list', { name: 'Approved agent history' })).not.toBeInTheDocument();
  expect(screen.queryByRole('textbox')).not.toBeInTheDocument();
  await user.click(address());
  expect(question()).toHaveValue('');
  expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
  act(() => connection.update(null));
  expect(screen.queryByRole('region', { name: 'Space agent' })).not.toBeInTheDocument();
  expect(connection.channel.ask).not.toHaveBeenCalled();
});
