// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { ErrorFallback } from './ErrorBoundary';

it('keeps recovery prominent and technical details closed until requested', () => {
  const onReload = vi.fn();
  const message = 'Failed to fetch dynamically imported module: http://localhost/SessionScreen.tsx';
  render(<ErrorFallback message={message} onReload={onReload} />);
  expect(screen.getByRole('img', { name: 'Vis' })).toBeVisible();
  expect(screen.queryByRole('heading')).toBeNull();
  const reload = screen.getByRole('button', { name: 'Reload Vis' });
  expect(screen.queryByText(/Your sessions are on the gateway/)).toBeNull();
  expect(screen.getByText('Technical details').compareDocumentPosition(reload) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
  expect(reload).toHaveClass('bg-accent');
  expect(screen.getByText(message)).not.toBeVisible();
  fireEvent.click(screen.getByText('Technical details'));
  expect(screen.getByText(message).closest('pre > code')).toBeVisible();
  fireEvent.click(reload);
  expect(onReload).toHaveBeenCalledOnce();
});

it('omits empty diagnostics', () => {
  render(<ErrorFallback message=" " onReload={vi.fn()} />);
  expect(screen.queryByText('Technical details')).toBeNull();
});
