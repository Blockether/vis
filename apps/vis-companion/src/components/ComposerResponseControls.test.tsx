// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { ComposerResponseControls } from './ComposerResponseControls';

afterEach(cleanup);

describe('composer response controls', () => {
  // User report: the reasoning, thinking summary and speed chips crowded the composer.
  it('shows only the model, even when the model has other knobs', () => {
    const cycle = { label: 'Reasoning', value: 'balanced', busy: false, cycle: vi.fn() };
    const choose = vi.fn();
    render(<ComposerResponseControls controls={{
      model: { title: 'Model', value: 'model', choose },
      reasoning: cycle,
      verbosity: { ...cycle, label: 'Verbosity' },
      thinking: { enabled: true, busy: false, toggle: vi.fn() },
      speed: { ...cycle, label: 'Speed' },
    }} />);
    const [model] = screen.getAllByRole('button');
    expect(screen.getAllByRole('button')).toHaveLength(1);
    expect(model).toHaveAccessibleName('Change provider and model');
    // A press keeps the caret in the draft.
    expect(fireEvent.pointerDown(model!)).toBe(false);
    fireEvent.click(model!);
    expect(choose).toHaveBeenCalledWith(model);
  });

  it('lets a long model name shrink', () => {
    render(
      <ComposerResponseControls
        controls={{ model: { value: 'anthropic-coding-plan/claude-opus-5-5', title: 'anthropic-coding-plan/claude-opus-5-5', choose: vi.fn() } }}
      />,
    );
    const model = screen.getByRole('button', { name: 'Change provider and model' });
    expect(model).toHaveClass('min-w-0', 'shrink');
    expect(within(model).getByText('anthropic-coding-plan/')).toHaveClass('hidden', 'sm:inline');
  });
});
