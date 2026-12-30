// @vitest-environment jsdom
import { useState } from 'react';
import { cleanup, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it } from 'vitest';
import type { ModelsValue } from '@/lib/wire.generated';
import { ModelPriorityEditor } from './ModelPriorityEditor';

afterEach(cleanup);

function Editor() {
  const [value, setValue] = useState<ModelsValue>({ mode: 'recommended', preset: 'balanced', custom: null });
  const a = { provider: 'one', model: 'alpha' };
  const b = { provider: 'two', model: 'beta' };
  return <ModelPriorityEditor label="Model routing" value={value} available={[a, b]} labels={{}} accounts={{}}
    presets={{ balanced: [a, b], quality: [b], cost: [a] }} onChange={setValue} onAdd={() => {}} />;
}

it('fills only the active routing tab', async () => {
  const user = userEvent.setup();
  render(<Editor />);
  const recommended = screen.getByRole('tab', { name: 'Recommended' });
  const custom = screen.getByRole('tab', { name: 'Custom' });
  expect(recommended).toHaveClass('bg-accent');
  expect(recommended).not.toHaveClass('emphasis-strong');
  expect(recommended).not.toHaveClass('rounded-full');
  expect(recommended).not.toHaveClass('border-b');
  expect(custom).not.toHaveClass('bg-accent');
  await user.click(custom);
  expect(custom).toHaveClass('bg-accent');
  expect(custom).not.toHaveClass('emphasis-strong');
  expect(recommended).not.toHaveClass('bg-accent');
});

it('seeds Custom once and keeps edits across preset changes', async () => {
  const user = userEvent.setup();
  render(<Editor />);
  expect(screen.queryByText('Model priority')).toBeNull();
  expect(screen.queryByRole('list')).toBeNull();
  await user.click(screen.getByText('Custom'));
  await user.click(screen.getByLabelText('Move two/beta up'));
  expect(screen.getAllByRole('listitem')[0]).toHaveTextContent('beta');
  await user.click(screen.getByText('Recommended'));
  await user.click(screen.getByText('Cost effective'));
  expect(screen.queryByText('beta')).toBeNull();
  await user.click(screen.getByText('Custom'));
  expect(screen.getAllByRole('listitem')[0]).toHaveTextContent('beta');
  await user.click(screen.getByLabelText('Remove two/beta'));
  expect(screen.queryByText('beta')).toBeNull();
});
