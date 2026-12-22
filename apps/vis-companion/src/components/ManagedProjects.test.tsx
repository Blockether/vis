// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { ManagedProjects } from './ManagedProjects';

afterEach(cleanup);

const project = { id: '471cc507-cf71-4401-9e09-6658cf6cd6af', name: 'Reports' };
const button = (name: string) => screen.getByRole('button', { name });
const click = (name: string) => fireEvent.click(button(name));
const input = () => screen.getByRole('textbox', { name: 'Project name' });
const edit = (value: string) => fireEvent.change(input(), { target: { value } });
function deferredProject() {
  let resolve!: (value: typeof project) => void;
  const promise = new Promise<typeof project>((done) => { resolve = done; });
  return { promise, resolve };
}

function start() {
  click('New private project');
  edit(project.name);
}

it('hides without permission and discards a cancelled draft without choosing a host folder', () => {
  const access = { create: vi.fn() };
  const page = render(<ManagedProjects />);
  expect(page.container).toBeEmptyDOMElement();
  page.rerender(<ManagedProjects access={access} />);
  start();
  expect(page.container.querySelector('input[type=file]')).toBeNull();
  expect(screen.queryByText(/folder/i)).toBeNull();
  click('Cancel');
  click('New private project');
  expect(input()).toHaveValue('');
  fireEvent.keyDown(input(), { key: 'Escape' });
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(access.create).not.toHaveBeenCalled();
});

it('blocks paths, controls, untrimmed names and names over 255 UTF-8 bytes', () => {
  const access = { create: vi.fn() };
  render(<ManagedProjects access={access} />);
  click('New private project');
  for (const bad of ['', ' ', ' x', 'x ', '.', '..', '/tmp', '../a', 'a\\b', 'C:abc', 'a\tb', 'ą'.repeat(128)]) {
    edit(bad);
    expect(button('Create project')).toBeDisabled();
    fireEvent.submit(input().closest('form')!);
  }
  expect(access.create).not.toHaveBeenCalled();
  edit('ą'.repeat(127) + 'a');
  expect(button('Create project')).toBeEnabled();
});

it('sends only the name once and shows the private result without the ID', async () => {
  const pending = deferredProject();
  const access = { create: vi.fn(() => pending.promise) };
  render(<ManagedProjects access={access} />);
  start();
  click('Create project');
  fireEvent.submit(input().closest('form')!);
  expect(button('Create project')).toBeDisabled();
  expect(button('Cancel')).toBeDisabled();
  expect(input()).toBeDisabled();
  expect(access.create.mock.calls).toEqual([[project.name]]);
  await act(async () => pending.resolve(project));
  expect(screen.getByText('Private project created')).toBeVisible();
  expect(screen.getByText(project.name)).toBeVisible();
  expect(screen.queryByText(project.id)).toBeNull();
  expect(screen.queryByRole('textbox')).toBeNull();
});

it('keeps failures generic, rejects mismatches and supports retry', async () => {
  const access = { create: vi.fn().mockRejectedValueOnce(new Error('/secret'))
    .mockResolvedValueOnce({ ...project, name: '/secret' }).mockResolvedValueOnce(project) };
  render(<ManagedProjects access={access} />);
  start();
  for (let attempt = 0; attempt < 2; attempt++) {
    click('Create project');
    await screen.findByText('Could not create project');
    expect(screen.queryByText(/secret/)).toBeNull();
    expect(input()).toHaveValue(project.name);
  }
  click('Create project');
  await screen.findByText('Private project created');
});

it('never carries drafts or late results to another identity', async () => {
  const pending = deferredProject();
  const first = { create: vi.fn(() => pending.promise) };
  const second = { create: vi.fn() };
  const page = render(<ManagedProjects access={first} />);
  start();
  click('Create project');
  page.rerender(<ManagedProjects access={second} />);
  click('New private project');
  await act(async () => pending.resolve(project));
  expect(input()).toHaveValue('');
  expect(screen.queryByText(project.name)).toBeNull();
  edit('Draft');
  page.rerender(<ManagedProjects />);
  page.rerender(<ManagedProjects access={second} />);
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(second.create).not.toHaveBeenCalled();
});
