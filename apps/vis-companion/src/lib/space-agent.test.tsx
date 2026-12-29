// @vitest-environment jsdom
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import fixture from '../../../../contract/fixtures/space-agent.json';
import limits from '../../../../contract/fixtures/space-agent-limits.json';
import { SpaceAgentPanel } from '../components/SpaceAgentPanel';
import { bindSpaceAgent, spaceAgentWire, type AuthenticatedSpaceAgentChannel, type SpaceAgentSnapshot } from './space-agent';

const { offer, ask, accepted, entry } = fixture;
const otherId = 'a'.repeat(64);
const otherSpace = `space:${'b'.repeat(32)}`;
const { message, ...memberBinding } = offer;
const ownerView = { ...memberBinding, scope: '6'.repeat(64) };
const member = { role: 'member', binding: memberBinding, frame: offer, entries: [entry] } as const;
const owner = { role: 'owner', binding: ownerView, frame: ownerView } as const;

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
    read: vi.fn<AuthenticatedSpaceAgentChannel['read']>(),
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

function requireMemberView(connection: ReturnType<typeof local>) {
  const view = connection.bind();
  if (view?.role !== 'member') throw new Error('Expected bound member view');
  return view;
}

const labels = new Map([
  [offer.agent, 'Space agent'], [offer.audience[0], 'Owner role'], [offer.audience[1], 'Member role'],
]);
const file = { scope: offer.scope, space: offer.space, message, label: 'Reviewed note' };
const question = () => screen.getByRole('textbox', { name: 'Question for the agent' });
const send = () => screen.getByRole('button', { name: 'Send question' });
const address = () => screen.getByRole('button', { name: 'Address agent' });

it('validates every shared message and rejects extra keys even on acknowledgement and history', () => {
  const listing = { ticket: otherId, alias: 'Research', attached: false, audience: otherId };
  const discovery = { alias: 'Research', human: otherId, offer: memberBinding, audience: otherId };
  const catalog = { audience: otherId, own: [{ session: 'private', handle: otherId }], peers: [] };
  const access = { audience: otherId, rows: [{ ticket: otherId, human: otherId, alias: 'Research', kind: 'invited' }] };
  const frames = { offer, ask, ownerView, accepted, entry, listing, discovery, catalog, access, changed: { accepted: true } };
  expect(spaceAgentWire.discovery({ ...discovery, offer })).toBe(false);
  expect(spaceAgentWire.listing({ ...listing, alias: '../Research' })).toBe(false);
  for (const kind of Object.keys(spaceAgentWire) as (keyof typeof spaceAgentWire)[]) {
    expect(spaceAgentWire[kind](frames[kind])).toBe(true);
    expect(spaceAgentWire[kind]({ ...frames[kind], action: kind })).toBe(false);
  }
  expect(spaceAgentWire.offer(memberBinding)).toBe(true);
  expect(spaceAgentWire.offer({ ...offer, message: undefined })).toBe(false);
  expect(spaceAgentWire.ownerView({ ...ownerView, audience: [otherId] })).toBe(false);
  expect(spaceAgentWire.ownerView({ ...ownerView, audience: [otherId, otherId] })).toBe(false);
  const sparseAudience = [...offer.audience];
  sparseAudience.length++;
  expect(spaceAgentWire.offer({ ...offer, audience: sparseAudience })).toBe(false);
  expect(spaceAgentWire.offer({ ...offer, scope: `${'a'.repeat(63)}\n` })).toBe(false);
  expect(spaceAgentWire.offer({ ...offer, space: `space:${'a'.repeat(31)}\n` })).toBe(false);
  expect(spaceAgentWire.ownerView({ ...ownerView, message })).toBe(false);
  expect(spaceAgentWire.ownerView({ ...ownerView, ticket: otherId, body: entry.body })).toBe(false);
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

it('rejects empty history bodies without trimming them', () => {
  expect(spaceAgentWire.entry({ ...entry, body: limits.invalidBody })).toBe(false);
  expect(spaceAgentWire.entry({ ...entry, body: ' ' })).toBe(true);
});

const maxFileBytes = 1024 * 1024;
const attachment = { name: 'result.cbor', media_type: 'application/cbor', size: 12 };

it('accepts text-only history and up to eight metadata records totaling one MiB', () => {
  expect(spaceAgentWire.entry({ agent: entry.agent, id: entry.id, body: entry.body })).toBe(true);
  expect(spaceAgentWire.entry({ ...entry, files: [attachment] })).toBe(true);
  const files = Array.from({ length: 8 }, (_, index) => ({
    name: `${'é'.repeat(127)}${index}`, media_type: 'é'.repeat(127), size: index === 0 ? maxFileBytes : 0,
  }));
  expect(spaceAgentWire.entry({ ...entry, files })).toBe(true);
});

it('rejects malformed, oversized or non-metadata attachment lists', () => {
  for (const files of [undefined, null, {}, [], Array(1),
    Array.from({ length: 9 }, (_, index) => ({ ...attachment, name: `${index}` })),
    [attachment, { ...attachment, size: 0 }],
    [attachment, { ...attachment, name: 'large.cbor', size: maxFileBytes }],
    [{ ...attachment, size: maxFileBytes + 1 }],
    [{ ...attachment, size: -1 }], [{ ...attachment, size: 0.5 }], [{ ...attachment, size: '12' }],
    [{ ...attachment, url: 'https://example.invalid' }], [{ ...attachment, path: 'result.cbor' }],
    [{ ...attachment, bytes: '' }],
  ]) {
    expect(spaceAgentWire.entry({ ...entry, files })).toBe(false);
  }
});

it('uses Rust name and media type validation without a MIME allowlist', () => {
  for (const name of ['', ' leading', 'trailing\u00a0', 'trailing.', '/', '\\', ':', 'a\u007fb', 'a\u0085b', '\ud800', 'é'.repeat(128)]) {
    expect(spaceAgentWire.entry({ ...entry, files: [{ ...attachment, name }] })).toBe(false);
  }
  for (const media_type of ['', ' \u00a0', 'text/plain\r\n', 'x\u0085y', '\ud800', 'é'.repeat(128)]) {
    expect(spaceAgentWire.entry({ ...entry, files: [{ ...attachment, media_type }] })).toBe(false);
  }
  expect(spaceAgentWire.entry({ ...entry, files: [{ ...attachment, media_type: ' application/cbor ' }] })).toBe(true);
});

const raster = { name: 'chart.png', media_type: 'image/png', size: 1 };
const rasterBlob = () => new Blob(['x'], { type: raster.media_type });
const previewRaster = () => screen.getByRole('button', { name: `Preview ${raster.name}` });

it.each([member, owner])('previews and downloads selected files in the authenticated $role history view', async snapshot => {
  const untrusted = { ...entry, id: entry.id + 1, body: 'Invalid metadata', files: [{ ...attachment, path: 'unsafe' }] };
  const pin = { ...snapshot, entries: [{ ...entry, files: [attachment, raster] }, untrusted] };
  const connection = local(pin);
  const source = rasterBlob();
  const data = new Blob(['abcdefghijkl'], { type: attachment.media_type });
  connection.channel.read.mockImplementation(async (_message, index) => index === 0 ? data : source);
  const create = vi.fn<(blob: Blob) => string>().mockReturnValueOnce('blob:preview').mockReturnValueOnce('blob:download');
  const revoke = vi.fn();
  vi.stubGlobal('URL', class extends URL { static createObjectURL = create; static revokeObjectURL = revoke; });
  const downloads: string[] = [];
  const click = vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(function (this: HTMLAnchorElement) {
    downloads.push(this.download);
  });
  try {
    const user = userEvent.setup();
    const panel = render(<SpaceAgentPanel channel={connection.channel} labels={labels} />);
    const list = screen.getByRole('list', { name: 'Reply attachments' });
    const rows = within(list).getAllByRole('listitem');
    expect(rows[0]).toHaveTextContent(attachment.name);
    expect(rows[0]).toHaveTextContent('application/cbor · 12 bytes');
    expect(rows[1]).toHaveTextContent('image/png · 1 byte');
    expect(within(rows[0]!).queryByRole('button', { name: /preview/i })).not.toBeInTheDocument();
    expect(within(list).queryByRole('link')).not.toBeInTheDocument();
    expect(screen.queryByText(untrusted.body)).not.toBeInTheDocument();
    expect(connection.channel.read).not.toHaveBeenCalled();

    await user.click(previewRaster());
    expect(await screen.findByRole('img', { name: raster.name })).toBeVisible();
    expect(connection.channel.read).toHaveBeenNthCalledWith(1, entry.id, 1, pin, expect.any(AbortSignal));
    panel.rerender(<SpaceAgentPanel channel={connection.channel} labels={new Map(labels)} />);
    expect(connection.channel.read).toHaveBeenCalledTimes(1);
    const previewSignal = connection.channel.read.mock.calls[0]![3];
    await user.click(screen.getByRole('button', { name: `Hide preview of ${raster.name}` }));
    expect(previewSignal.aborted).toBe(true);
    expect(revoke).toHaveBeenCalledWith('blob:preview');

    await user.click(screen.getByRole('button', { name: `Download ${attachment.name}` }));
    expect(connection.channel.read).toHaveBeenNthCalledWith(2, entry.id, 0, pin, expect.any(AbortSignal));
    expect(downloads).toEqual([attachment.name]);
    expect(create.mock.calls[1]?.[0]).toMatchObject({ size: data.size, type: 'application/octet-stream' });
    await vi.waitFor(() => expect(revoke).toHaveBeenCalledWith('blob:download'), { timeout: 2_000 });
  } finally {
    click.mockRestore();
    vi.unstubAllGlobals();
  }
});

it('aborts pending preview and download on snapshot replacement and ignores late bytes', async () => {
  const pin = { ...member, entries: [{ ...entry, files: [raster] }] };
  const connection = local(pin);
  let finish!: (blob: Blob) => void;
  const pending = new Promise<Blob>(resolve => { finish = resolve; });
  connection.channel.read.mockReturnValue(pending);
  const create = vi.fn();
  vi.stubGlobal('URL', class extends URL { static createObjectURL = create; });
  try {
    const user = userEvent.setup();
    render(<SpaceAgentPanel channel={connection.channel} labels={labels} />);
    await user.click(previewRaster());
    await user.click(screen.getByRole('button', { name: `Download ${raster.name}` }));
    expect(connection.channel.read).toHaveBeenCalledTimes(2);
    act(() => connection.update({ ...pin }));
    expect(connection.channel.read.mock.calls.every(([, , , signal]) => signal.aborted)).toBe(true);
    await act(async () => finish(rasterBlob()));
    expect(create).not.toHaveBeenCalled();
    expect(screen.queryByRole('img')).not.toBeInTheDocument();
    expect(previewRaster()).toHaveAttribute('aria-expanded', 'false');
    expect(screen.queryByRole('alert')).not.toBeInTheDocument();
  } finally {
    vi.unstubAllGlobals();
  }
});

it('rejects unlisted addresses, changed metadata, invalid bytes and stale or aborted reads', async () => {
  const pin = { ...member, entries: [{ ...entry, files: [raster] }, { ...entry, id: entry.id + 1, agent: otherId, files: [raster] }] };
  const connection = local(pin);
  const { readFile } = requireMemberView(connection);
  const abort = new AbortController();
  for (const [message, index, file] of [
    [entry.id + 1, 0, raster], [entry.id, -1, raster], [entry.id, 0.5, raster], [entry.id, 1, raster],
    [entry.id, 0, { ...raster, name: 'other.png' }], [entry.id, 0, { ...raster, media_type: 'text/plain' }],
    [entry.id, 0, { ...raster, size: 2 }],
  ] as const) {
    await expect(readFile(message, index, file, abort.signal)).rejects.toThrow('does not match');
  }
  const alreadyAborted = new AbortController();
  alreadyAborted.abort();
  await expect(readFile(entry.id, 0, raster, alreadyAborted.signal)).rejects.toMatchObject({ name: 'AbortError' });
  expect(connection.channel.read).not.toHaveBeenCalled();

  for (const blob of [new Blob([], { type: raster.media_type }), new Blob(['x'], { type: 'text/plain' })]) {
    connection.channel.read.mockResolvedValueOnce(blob);
    await expect(readFile(entry.id, 0, raster, abort.signal)).rejects.toThrow('metadata');
  }
  connection.channel.read.mockResolvedValue(rasterBlob());
  const cancelled = readFile(entry.id, 0, raster, abort.signal);
  abort.abort();
  await expect(cancelled).rejects.toMatchObject({ name: 'AbortError' });
  const current = new AbortController();
  const stale = readFile(entry.id, 0, raster, current.signal);
  connection.update({ ...pin });
  expect(current.signal.aborted).toBe(false);
  await expect(stale).rejects.toThrow('not current');
  await expect(readFile(entry.id, 0, raster, current.signal)).rejects.toThrow('not current');
  expect(connection.channel.read).toHaveBeenCalledTimes(4);
});

it('binds only the authenticated role, target and ordered audience', () => {
  expect(local(null).bind()).toBeNull();
  for (const frame of [ownerView, { ...offer, audience: [...offer.audience].reverse() }, { ...offer, agent: otherId },
    { ...offer, scope: otherId }, { ...offer, space: otherSpace }, { ...offer, audience: [...offer.audience, otherId] }]) {
    expect(local({ ...member, frame }).bind()).toBeNull();
  }
  expect(local({ ...owner, frame: { ...ownerView, message } }).bind()).toBeNull();
  expect(local({ ...owner, frame: { ...ownerView, audience: ownerView.audience.map(id => ({ id, label: 'Spoofed' })) } }).bind()).toBeNull();
});

it('validates calls and prevents duplicate sends across separate bindings', async () => {
  const connection = local(member);
  const first = requireMemberView(connection).port;
  const second = requireMemberView(connection).port;
  const { message: _, ...withoutFile } = ask;
  expect(_).toBe(message);
  await expect(first.ask(withoutFile)).rejects.toThrow();
  await expect(first.ask({ ...ask, message: message + 1 })).rejects.toThrow();
  await expect(first.ask({ ...ask, space: otherSpace })).rejects.toThrow();
  expect(connection.channel.ask).not.toHaveBeenCalled();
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
  const view = requireMemberView(connection);
  await expect(view.port.ask(ask)).rejects.toThrow();
  await expect(view.port.ask({ scope, space, agent, question })).resolves.toBeUndefined();
  expect(connection.channel.ask).toHaveBeenCalledExactlyOnceWith({ scope, space, agent, question }, snapshot);
});

it('fails closed for missing, stale or malformed acknowledgements without a retry', async () => {
  for (const ack of [null, { ...accepted, scope: otherId }, { ...accepted, space: otherSpace }, { ...accepted, extra: true }]) {
    const connection = local(member, ack);
    const view = requireMemberView(connection);
    await expect(view.port.ask(ask)).rejects.toThrow();
    expect(view.sent()).toBe(true);
    await expect(requireMemberView(connection).port.ask(ask)).rejects.toThrow();
    expect(connection.channel.ask).toHaveBeenCalledOnce();
  }
});

it('rejects a retired pin before sending and at acknowledgement time', async () => {
  const connection = local(member);
  const view = requireMemberView(connection);
  const pending = view.port.ask(ask);
  connection.update(null);
  await expect(pending).rejects.toThrow();
  await expect(view.port.ask(ask)).rejects.toThrow();
  expect(bindSpaceAgent(connection.channel, member)).toBeNull();
  expect(connection.channel.ask).toHaveBeenCalledOnce();
});

it('binds the owner to history with no action port and rejects a retired pin', () => {
  const connection = local({ ...owner, entries: [entry, { ...entry, agent: otherId }] });
  const pin = connection.channel.current();
  expect(connection.bind()).toMatchObject({ role: 'owner', ownerView, entries: [entry] });
  expect(connection.bind()).not.toHaveProperty('port');
  connection.update(null);
  expect(bindSpaceAgent(connection.channel, pin)).toBeNull();
  expect(connection.channel.ask).not.toHaveBeenCalled();
});

it('renders actual member controls and sends a bound file only after explicit selection', async () => {
  const user = userEvent.setup();
  const connection = local(member);
  render(<SpaceAgentPanel channel={connection.channel} labels={labels} file={file} />);
  expect(screen.queryByRole('textbox')).not.toBeInTheDocument();
  const history = screen.getByRole('list', { name: 'Published agent history' });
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

it('shows only published owner history and nothing for a withheld reply, with no manual step', () => {
  const connection = local(owner);
  render(<SpaceAgentPanel channel={connection.channel} labels={labels} />);
  expect(screen.getByRole('region', { name: 'Space agent' })).toBeVisible();
  expect(screen.queryByRole('button')).not.toBeInTheDocument();
  expect(screen.queryByRole('list', { name: 'Published agent history' })).not.toBeInTheDocument();
  act(() => connection.update({ ...owner, entries: [entry] }));
  expect(within(screen.getByRole('list', { name: 'Published agent history' })).getByText(entry.body)).toBeVisible();
  expect(screen.queryByRole('button')).not.toBeInTheDocument();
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
  expect(screen.queryByRole('list', { name: 'Published agent history' })).not.toBeInTheDocument();
  expect(screen.queryByRole('textbox')).not.toBeInTheDocument();
  await user.click(address());
  expect(question()).toHaveValue('');
  expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
  act(() => connection.update(null));
  expect(screen.queryByRole('region', { name: 'Space agent' })).not.toBeInTheDocument();
  expect(connection.channel.ask).not.toHaveBeenCalled();
});
