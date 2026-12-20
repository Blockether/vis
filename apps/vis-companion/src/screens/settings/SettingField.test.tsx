// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import userEvent, { PointerEventsCheckLevel } from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import type { GatewayClient } from '../../lib/gateway';
import type { SettingValue, Toggle } from '../../lib/types';
import { SettingField } from './SettingField';
import { SettingMachine } from './setting-context';
import runtimeConfig from '../../../../../contract/fixtures/runtime-config.json';

afterEach(cleanup);

function renderField(setting: Toggle, value: SettingValue) {
  const onChange = vi.fn();
  const onRawChange = vi.fn();
  const { container } = render(
    <SettingField
      setting={setting}
      value={value}
      disabled={false}
      onChange={onChange}
      onRawChange={onRawChange}
    />,
  );
  // An access editor and its stored cards start folded; open them, as a person does before an edit.
  container.querySelectorAll('legend > button[aria-expanded="false"]').forEach((editor) => fireEvent.click(editor));
  container.querySelectorAll('[data-disclosure-toggle]').forEach((card) => fireEvent.click(card));
  return { onChange, onRawChange };
}

// Regression: every stored card stood open, so a few roots or rules filled the screen.
it('folds stored cards to one row each and opens a card that the person adds', () => {
  const setting: Toggle = { id: 'network', label: 'Network', type: 'object', editor: 'network' };
  const rules = [{ host: 'api.example.com', access: 'read-only' }, { host: '10.0.0.5', access: 'none' }];
  const { rerender } = render(
    <SettingField setting={setting} value={{ rules }} disabled={false} onChange={vi.fn()} onRawChange={vi.fn()} />,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Network', expanded: false }));
  expect(screen.getByRole('button', { name: 'api.example.com (Read only) 1 / 2', expanded: false })).toBeTruthy();
  expect(screen.getByRole('button', { name: '10.0.0.5 (Blocked) 2 / 2', expanded: false })).toBeTruthy();
  expect(screen.queryByRole('textbox', { name: 'Rule host 1' })).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /^api\.example\.com/ }));
  expect(screen.getByRole('textbox', { name: 'Rule host 1' })).toHaveValue('api.example.com');
  rerender(
    <SettingField setting={setting} value={{ rules: [...rules, { host: '', access: 'read-only' }] }}
      disabled={false} onChange={vi.fn()} onRawChange={vi.fn()} />,
  );
  expect(screen.getByRole('textbox', { name: 'Rule host 3' })).toHaveValue('');
  expect(screen.queryByRole('textbox', { name: 'Rule host 2' })).toBeNull();
});

it('edits opaque root settings and removes the field when cleared', () => {
  const { runtime_settings: runtimeSettings, ...root } = runtimeConfig.filesystem.roots[0];
  const { onChange } = renderField(
    { id: 'filesystem_roots', label: 'Filesystem roots', type: 'array', editor: 'paths' },
    [{ ...root, runtime_settings: runtimeSettings, description: 'Project notes' }],
  );
  const settings = screen.getByRole('textbox', { name: 'Runtime settings for root 1' });
  expect(settings).toHaveValue(JSON.stringify(runtimeSettings));
  fireEvent.change(settings, { target: { value: '{"another-runtime":{"custom":true}}' } });
  expect(onChange).toHaveBeenLastCalledWith([
    { ...root, runtime_settings: { 'another-runtime': { custom: true } }, description: 'Project notes' },
  ]);
  fireEvent.change(settings, { target: { value: '{"another-runtime":[]}' } });
  expect(settings).toHaveAttribute('aria-invalid', 'true');
  expect(onChange).toHaveBeenCalledTimes(1);
  fireEvent.change(settings, { target: { value: '{"Invalid ID":{}}' } });
  expect(settings).toHaveAttribute('aria-invalid', 'true');
  expect(onChange).toHaveBeenCalledTimes(1);
  fireEvent.change(settings, { target: { value: '' } });
  expect(onChange).toHaveBeenLastCalledWith([{ ...root, description: 'Project notes' }]);
  fireEvent.change(screen.getByRole('textbox', { name: 'Root description 1' }), {
    target: { value: '' },
  });
  expect(onChange).toHaveBeenLastCalledWith([{ ...root, runtime_settings: runtimeSettings }]);
});

it('edits the allowed requests of one host rule and drops a cleared path', () => {
  const docs = {
    host: 'gateway.example.com',
    access: 'read-only',
    allow: [{ method: 'GET', path: '/v1/*' }],
  };
  const api = { host: '10.0.0.5', access: 'read-write', allow: [{ method: 'POST' }] };
  const { onChange } = renderField(
    { id: 'network', label: 'Network', type: 'object', editor: 'network' },
    { rules: [docs, api] },
  );
  fireEvent.change(screen.getByRole('textbox', { name: 'Rule 1 request 1 path' }), {
    target: { value: '' },
  });
  expect(onChange).toHaveBeenLastCalledWith({
    rules: [{ ...docs, allow: [{ method: 'GET' }] }, api],
  });
  fireEvent.click(screen.getByRole('button', { name: 'Add allowed request to rule 2' }));
  expect(onChange).toHaveBeenLastCalledWith({
    rules: [docs, { ...api, allow: [{ method: 'POST' }, { method: 'GET' }] }],
  });
  fireEvent.click(screen.getByRole('button', { name: 'Remove rule 1 request 1' }));
  expect(onChange).toHaveBeenLastCalledWith({ rules: [{ ...docs, allow: [] }, api] });
});

it('picks request methods from a list instead of typed text', async () => {
  const docs = { host: 'gateway.example.com', access: 'read-only', allow: [{ method: 'GET' }] };
  const { onChange } = renderField(
    { id: 'network', label: 'Network', type: 'object', editor: 'network' },
    { rules: [docs] },
  );
  expect(screen.queryByRole('textbox', { name: 'Rule 1 request 1 method' })).toBeNull();
  await userEvent.click(screen.getByRole('combobox', { name: 'Rule 1 request 1 method' }));
  await userEvent.click(screen.getByRole('option', { name: 'POST' }));
  expect(onChange).toHaveBeenLastCalledWith({ rules: [{ ...docs, allow: [{ method: 'POST' }] }] });
  await userEvent.click(screen.getByRole('combobox', { name: 'Rule 1 methods' }));
  await userEvent.click(screen.getByRole('option', { name: 'PUT' }));
  expect(onChange).toHaveBeenLastCalledWith({ rules: [{ ...docs, methods: ['PUT'] }] });
});

it('fills the root name from the folder until someone types another name', () => {
  const docs = { id: 'docs', path: '~/docs', access: 'read-only' };
  const named = { id: 'notes', path: '~/docs', access: 'read-only' };
  const { onChange } = renderField(
    { id: 'filesystem_roots', label: 'Filesystem roots', type: 'array', editor: 'paths' },
    [docs, named],
  );
  fireEvent.change(screen.getByRole('textbox', { name: 'Root path 1' }), { target: { value: '~/code/vis' } });
  expect(onChange).toHaveBeenLastCalledWith([{ ...docs, id: 'vis', path: '~/code/vis' }, named]);
  fireEvent.change(screen.getByRole('textbox', { name: 'Root path 2' }), { target: { value: '~/code/vis' } });
  expect(onChange).toHaveBeenLastCalledWith([docs, { ...named, path: '~/code/vis' }]);
  expect(screen.getByRole('textbox', { name: 'Runtime settings for root 1' })).toHaveValue('');
});

it('adds a filesystem root from a folder chosen on the machine', async () => {
  const browse = vi.fn(async (asked?: string) => {
    const path = !asked || asked === '~' ? '/Users/me' : asked;
    return {
      path,
      parent: path === '/Users/me' ? '/Users' : '/Users/me',
      home: '/Users/me',
      is_truncated: false,
      entries:
        path === '/Users/me' ? [{ name: 'notes', path: '/Users/me/notes', entry_count: 3, is_repo: false }] : [],
    };
  });
  const onChange = vi.fn();
  render(
    <SettingMachine.Provider value={{ client: { browse } as unknown as GatewayClient, label: 'tower' }}>
      <SettingField
        setting={{ id: 'filesystem_roots', label: 'Filesystem roots', type: 'array', editor: 'paths' }}
        value={[]}
        disabled={false}
        onChange={onChange}
        onRawChange={vi.fn()}
      />
    </SettingMachine.Provider>,
  );
  // The field's column on the page: the sheet must keep to it.
  const column = vi
    .spyOn(HTMLFieldSetElement.prototype, 'getBoundingClientRect')
    .mockReturnValue({ left: 40, width: 300, top: 0, bottom: 0, right: 340, height: 0, x: 40, y: 0 } as DOMRect);
  await userEvent.click(screen.getByRole('button', { name: 'Add filesystem root' }));
  column.mockRestore();
  // The sheet hangs from the pressed button, inside the field and as wide as it.
  const sheet = await screen.findByRole('dialog', { name: 'Choose folder on tower' });
  expect(sheet.style.getPropertyValue('--menu-top')).not.toBe('');
  expect(sheet.style.getPropertyValue('--menu-left')).toBe('40px');
  expect(sheet.style.getPropertyValue('--menu-width')).toBe('300px');
  // When the page scrolls, the sheet moves with its button and stays below it.
  const moved = vi
    .spyOn(HTMLButtonElement.prototype, 'getBoundingClientRect')
    .mockReturnValue({ left: 300, width: 28, top: 200, bottom: 228, right: 328, height: 28, x: 300, y: 200 } as DOMRect);
  fireEvent.scroll(document);
  moved.mockRestore();
  await waitFor(() => expect(sheet.style.getPropertyValue('--menu-top')).toBe('234px'));
  // The field already says what the sheet is for, so the sheet shows no title band.
  expect(screen.queryByText('Choose folder')).toBeNull();
  await userEvent.click(await screen.findByText('notes/'));
  await userEvent.click(await screen.findByRole('button', { name: /^Use folder/ }));
  await waitFor(() =>
    expect(onChange).toHaveBeenLastCalledWith([
      { id: 'notes', path: '/Users/me/notes', access: 'read-write' },
    ]),
  );
});
it('uses schema attributes but lets the gateway validate a parsed number', () => {
  const { onChange, onRawChange } = renderField(
    {
      id: 'inbound_port',
      label: 'Inbound port',
      type: 'number',
      editor: 'number',
      schema: 'config.json#/$defs/network/properties/inbound_ports/items',
    },
    8080,
  );
  const input = screen.getByRole<HTMLInputElement>('spinbutton', { name: 'Inbound port' });
  expect(input.getAttribute('min')).toBe('1');
  expect(input.getAttribute('max')).toBe('65535');
  expect(input.getAttribute('step')).toBe('1');
  for (const value of ['0', '65536', '1.5', '8443']) {
    fireEvent.change(input, { target: { value } });
    expect(onRawChange).toHaveBeenLastCalledWith(value, undefined);
    expect(onChange).toHaveBeenLastCalledWith(Number(value), true);
  }
  fireEvent.change(input, { target: { value: '' } });
  expect(onRawChange).toHaveBeenLastCalledWith('', 'Enter a number.');
  expect(onChange).toHaveBeenCalledTimes(4);
});

it('edits filesystem paths without changing the other access lists', () => {
  const { onChange, onRawChange } = renderField(
    { id: 'jail_filesystem', label: 'Filesystem access', type: 'object', editor: 'filesystem' },
    { allow: ['~/docs'], deny_read: ['~/private'], deny_write: ['~/readonly'] },
  );
  fireEvent.change(screen.getByRole('textbox', { name: 'Allowed paths 1' }), {
    target: { value: '~/project' },
  });
  expect(onChange).toHaveBeenLastCalledWith({
    allow: ['~/project'],
    deny_read: ['~/private'],
    deny_write: ['~/readonly'],
  });
  expect(onRawChange).not.toHaveBeenCalled();
});

it('edits list entries with ordinary controls', () => {
  const { onChange, onRawChange } = renderField(
    { id: 'jail_deny_exec', label: 'Denied executables', type: 'array', editor: 'list' },
    ['curl'],
  );
  fireEvent.change(screen.getByRole('textbox', { name: 'Denied executables 1' }), {
    target: { value: 'wget' },
  });
  expect(onChange).toHaveBeenLastCalledWith(['wget']);
  fireEvent.click(screen.getByRole('button', { name: 'Add denied executables' }));
  expect(onChange).toHaveBeenLastCalledWith(['curl', '']);
  fireEvent.click(screen.getByRole('button', { name: 'Remove Denied executables 1' }));
  expect(onChange).toHaveBeenLastCalledWith([]);
  expect(onRawChange).not.toHaveBeenCalled();
});

it('offers the tool names of a tools row for completion (issue #416)', () => {
  const { onChange } = renderField(
    {
      id: 'tools_deny',
      label: 'Denied tools',
      type: 'array',
      editor: 'tools',
      suggestions: ['vis.files.read', 'vis.files.write'],
    },
    ['vis.files.write'],
  );
  const entry = screen.getByRole('combobox', { name: 'Denied tools 1' });
  const options = document.getElementById(entry.getAttribute('list') ?? '')?.querySelectorAll('option');
  expect([...(options ?? [])].map((option) => option.value)).toEqual(['vis.files.read', 'vis.files.write']);
  fireEvent.change(entry, { target: { value: 'vis.files.*' } });
  expect(onChange).toHaveBeenLastCalledWith(['vis.files.*']);
});

it.each(['Root access 1', 'Rule access 1'])(
  'keeps %s closed after a second touch without changing the setting',
  async (label) => {
    const user = userEvent.setup({ pointerEventsCheck: PointerEventsCheckLevel.Never });
    const { onChange, onRawChange } = label.startsWith('Root')
      ? renderField(
          { id: 'filesystem_roots', label: 'Filesystem roots', type: 'array', editor: 'paths' },
          [{ id: 'docs', path: '~/docs', access: 'read-only' }],
        )
      : renderField(
          { id: 'network', label: 'Network', type: 'object', editor: 'network' },
          { rules: [{ host: 'gateway.example.com', access: 'read-only' }] },
        );
    const trigger = screen.getByRole('combobox', { name: label });
    const value = trigger.textContent;
    await user.pointer({ keys: '[TouchA]', target: trigger });
    expect(screen.getByRole('listbox', { name: label })).toBeVisible();

    await user.pointer({ keys: '[TouchA]', target: trigger });
    expect(screen.queryByRole('listbox')).not.toBeInTheDocument();
    expect(trigger).toHaveAttribute('aria-expanded', 'false');
    expect(trigger.textContent).toBe(value);
    expect(onChange).not.toHaveBeenCalled();
    expect(onRawChange).not.toHaveBeenCalled();
    await waitFor(() => expect(trigger).toHaveFocus());

    await user.pointer({ keys: '[TouchA]', target: trigger });
    expect(screen.getByRole('listbox', { name: label })).toBeVisible();
  },
);

const rootAccessLabel: Record<string, string> = { 'read-only': 'Read only', 'read-write': 'Read and write' };
const ruleAccessLabel: Record<string, string> = {
  'read-only': 'Read only',
  'read-write': 'All methods',
  none: 'Blocked',
};

const accessAliases: [string, string][] = [
  ['read-only', 'read-only'],
  ['readonly', 'read-only'],
  ['ro', 'read-only'],
  ['read-write', 'read-write'],
  ['readwrite', 'read-write'],
  ['rw', 'read-write'],
];

it.each(accessAliases)('shows unique root access choices for %s', async (access, canonical) => {
  const entry = { id: 'docs', path: '~/docs', access };
  const { onChange } = renderField(
    { id: 'filesystem_roots', label: 'Filesystem roots', type: 'array', editor: 'paths' },
    [entry],
  );
  const select = screen.getByRole('combobox', { name: 'Root access 1' });
  expect(select).toHaveTextContent(rootAccessLabel[canonical]);
  expect(onChange).not.toHaveBeenCalled();
  await userEvent.click(select);
  expect(screen.getAllByRole('option').map((option) => option.textContent)).toEqual([
    'Read only',
    'Read and write',
  ]);
  const next = canonical === 'read-only' ? 'read-write' : 'read-only';
  await userEvent.click(screen.getByRole('option', { name: rootAccessLabel[next] }));
  expect(onChange).toHaveBeenLastCalledWith([{ ...entry, access: next }]);
});

it.each([
  ...accessAliases,
  ['full', 'read-write'],
  ['all', 'read-write'],
  ['none', 'none'],
  ['deny', 'none'],
  ['closed', 'none'],
])('shows unique network access choices for %s', async (access, canonical) => {
  const entry = { host: 'gateway.example.com', access };
  const { onChange } = renderField(
    { id: 'network', label: 'Network', type: 'object', editor: 'network' },
    { allowed_domains: ['gateway.example.com'], rules: [entry] },
  );
  const select = screen.getByRole('combobox', { name: 'Rule access 1' });
  expect(select).toHaveTextContent(ruleAccessLabel[canonical]);
  expect(onChange).not.toHaveBeenCalled();
  await userEvent.click(select);
  expect(screen.getAllByRole('option').map((option) => option.textContent)).toEqual([
    'Read only',
    'All methods',
    'Blocked',
  ]);
  const next = canonical === 'read-only' ? 'read-write' : 'read-only';
  await userEvent.click(screen.getByRole('option', { name: ruleAccessLabel[next] }));
  expect(onChange).toHaveBeenLastCalledWith({
    allowed_domains: ['gateway.example.com'],
    rules: [{ ...entry, access: next }],
  });
});

it('keeps the surviving list input when a preceding duplicate is removed', () => {
  const setting: Toggle = { id: 'jail_deny_exec', label: 'Denied executables', type: 'array', editor: 'list' };
  const field = (value: string[]) => (
    <SettingField setting={setting} value={value} disabled={false} onChange={vi.fn()} onRawChange={vi.fn()} />
  );
  const { rerender } = render(field(['curl', 'curl']));
  const second = screen.getByRole('textbox', { name: 'Denied executables 2' });
  fireEvent.click(screen.getByRole('button', { name: 'Remove Denied executables 1' }));
  rerender(field(['curl']));
  expect(screen.getByRole('textbox', { name: 'Denied executables 1' })).toBe(second);
});
