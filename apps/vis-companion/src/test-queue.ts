import { fireEvent, screen } from '@testing-library/react';

const folded = { name: /^Queued(, \d+)?$/, expanded: false } as const;

/** Unfolds the queued tray if it is folded. A person does this to see its rows. */
export function openQueue(): void {
  const toggle = screen.queryByRole('button', folded);
  if (toggle) fireEvent.click(toggle);
}

/** Waits for the folded tray, then unfolds it. */
export async function showQueue(): Promise<void> {
  fireEvent.click(await screen.findByRole('button', folded));
}
