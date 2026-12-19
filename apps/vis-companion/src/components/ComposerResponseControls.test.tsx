// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { modelName } from './model-name';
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

  // User report: after a refresh the open picker jumped to the corner of the window.
  // The button had been mounted again, and the picker still stood on the old one.
  it('names each button it mounts, so an open picker follows it', () => {
    const follow = vi.fn();
    const controls = { model: { title: 'Model', value: 'model', choose: vi.fn(), follow } };
    const { rerender } = render(<ComposerResponseControls key="a" controls={controls} />);
    const first = screen.getByRole('button');
    expect(follow).toHaveBeenLastCalledWith(first);
    rerender(<ComposerResponseControls key="b" controls={controls} />);
    const second = screen.getByRole('button');
    expect(second).not.toBe(first);
    expect(follow).toHaveBeenLastCalledWith(second);
  });

  // User report: the chip read ANTHROPIC-CODING-PLAN/CLAUDE-OPUS-5-5. The logo names
  // the provider, so the chip shows the model and its reasoning level.
  it('shows the model and reasoning level, with the full route in the title', () => {
    render(
      <ComposerResponseControls
        controls={{
          model: {
            value: 'anthropic-coding-plan/claude-opus-5-5',
            title: 'anthropic-coding-plan/claude-opus-5-5',
            mark: <span data-testid="mark" />,
            choose: vi.fn(),
          },
          reasoning: { label: 'Reasoning', value: 'balanced', busy: false, cycle: vi.fn() },
        }}
      />,
    );
    const model = screen.getByRole('button', { name: 'Change provider and model' });
    // User report: like Codex, a spoken name and the level in a lighter ink.
    expect(model).toHaveTextContent('Claude Opus 5.5Balanced');
    expect(within(model).getByText('Claude Opus 5.5')).toHaveClass('emphasis-label');
    expect(within(model).getByText('Balanced')).toHaveClass('text-dialog-hint');
    expect(within(model).getByText('Balanced')).not.toHaveClass('slant-aside');
    expect(model).not.toHaveTextContent('anthropic-coding-plan');
    expect(model).toHaveAttribute('title', 'anthropic-coding-plan/claude-opus-5-5');
    expect(within(model).getByTestId('mark')).toBeInTheDocument();
    expect(model).toHaveClass('min-w-0', 'shrink');
    // User report: framed buttons clashed with the framed card; the model sits flat, a rule between name and level.
    expect(model).not.toHaveClass('border');
    expect(model.querySelector('[data-model-rule]')).toBeInTheDocument();
    // User report: a phone needs the model name beside the logo; only the level drops.
    expect(within(model).getByText('Claude Opus 5.5')).not.toHaveClass('max-sm:hidden');
    expect(within(model).getByText('Balanced')).toHaveClass('max-sm:hidden');
    expect(model).not.toHaveClass('max-sm:w-8');
  });

  it.each([
    ['claude-opus-5-5', 'Claude Opus 5.5'],
    ['gpt-6.3-astra', 'GPT-6.3 Astra'],
    ['gpt-5-codex', 'GPT-5 Codex'],
    ['glm-4.6', 'GLM 4.6'],
    ['claude-sonnet-4-20250514', 'Claude Sonnet 4 20250514'],
  ])('names %s as %s', (id, name) => {
    expect(modelName(id)).toBe(name);
  });
});
