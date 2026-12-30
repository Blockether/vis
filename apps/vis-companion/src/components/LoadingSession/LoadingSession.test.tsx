// @vitest-environment jsdom
// Regression, user report (paraphrased: I click a session, the click is taken, but sometimes the
// session does not load): when the code of the session screen came late, its pane was empty.
import { act, render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';

import { SessionArriving } from './LoadingSession';

it('says that the session loads, and offers a reload when its code does not come', async () => {
  vi.useFakeTimers();
  try {
    render(<SessionArriving />);
    expect(screen.getByRole('status', { name: 'Loading recent turns' })).toBeInTheDocument();
    await act(() => vi.advanceTimersByTimeAsync(9_000));
    expect(screen.queryByRole('button')).not.toBeInTheDocument();
    await act(() => vi.advanceTimersByTimeAsync(1_000));
    expect(screen.getByRole('button', { name: 'Reload' })).toBeInTheDocument();
  } finally {
    vi.useRealTimers();
  }
});
