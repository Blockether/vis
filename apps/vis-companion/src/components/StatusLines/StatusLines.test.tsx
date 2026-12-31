// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { StatusLines } from './StatusLines';

it('draws nothing without lines', () => {
  expect(render(<StatusLines lines={[]} />).container).toBeEmptyDOMElement();
});

it('gives each running line its own bar', () => {
  render(<StatusLines lines={[
    { id: 'a', text: 'Downloading model', state: 'running', progress: 0.42 },
    { id: 'b', text: 'Building index', state: 'running', progress: 0 },
  ]} />);
  expect(screen.getByRole('progressbar', { name: 'Downloading model' })).toHaveAttribute('aria-valuenow', '42');
  expect(screen.getByRole('progressbar', { name: 'Building index' })).toHaveAttribute('aria-valuenow', '0');
});

it('ends a running line of unknown length in dots', () => {
  render(<StatusLines lines={[{ id: 'a', text: 'Preparing', state: 'running' }]} />);
  expect(screen.getByRole('status')).toHaveTextContent('Preparing...');
  expect(screen.queryByRole('progressbar')).toBeNull();
});

it('shows a failure without a bar and lets the user dismiss it', () => {
  const onDismiss = vi.fn();
  render(<StatusLines lines={[{ id: 'a', text: 'Download failed', state: 'failed', progress: 0.5, onDismiss }]} />);
  expect(screen.getByRole('status')).toHaveTextContent(/^Download failed$/);
  expect(screen.queryByRole('progressbar')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Dismiss notice' }));
  expect(onDismiss).toHaveBeenCalledOnce();
});

it('uses a filled button with a retry icon', () => {
  const retry = { label: 'Retry the download', disabled: false, run: vi.fn() };
  render(<StatusLines lines={[{ id: 'a', text: 'Download failed', state: 'failed', retry }]} />);
  const button = screen.getByRole('button', { name: retry.label });
  expect(button).toHaveClass('relative', 'border', 'bg-accent');
  expect(button.querySelector('.lucide-refresh-cw')).toBeInTheDocument();
  expect(screen.getByRole('status')).not.toHaveClass('truncate');
  fireEvent.click(button);
  expect(retry.run).toHaveBeenCalledOnce();
});

it('separates a retry or action from dismissal only when both are present', () => {
  const retry = { label: 'Retry voice', disabled: false, run: vi.fn() };
  const action = { label: 'Open settings', run: vi.fn() };
  const line = { id: 'voice', text: 'Voice stopped', state: 'failed' } as const;
  const onDismiss = vi.fn();
  const view = render(<StatusLines lines={[{ ...line, onDismiss }]} />);
  expect(screen.queryByRole('separator')).toBeNull();
  view.rerender(<StatusLines lines={[{ ...line, retry }]} />);
  expect(screen.queryByRole('separator')).toBeNull();
  for (const control of [{ retry }, { action }]) {
    view.rerender(<StatusLines lines={[{ ...line, ...control, onDismiss }]} />);
    const divider = screen.getByRole('separator');
    expect(divider).toHaveAttribute('data-slot', 'separator');
    expect(divider).toHaveAttribute('aria-orientation', 'vertical');
    const button = screen.getByRole('button', { name: 'retry' in control ? retry.label : action.label });
    expect(button).toHaveClass('h-5', 'min-h-5');
    expect(button).toAppearBefore(divider);
    expect(divider).toAppearBefore(screen.getByRole('button', { name: 'Dismiss notice' }));
  }
});

it('leaves the announcement to another control', () => {
  render(<StatusLines lines={[{ id: 'a', text: 'Preparing', state: 'running', isAnnounced: false }]} />);
  expect(screen.queryByRole('status')).toBeNull();
});
