// @vitest-environment jsdom
import { act, cleanup, render, screen } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { scanWithNativeScanner } from '../lib/scan';
import { QrScanner, QrScannerView } from './QrScanner';

vi.mock('../lib/scan', async (importOriginal) => ({
  ...await importOriginal<typeof import('../lib/scan')>(),
  scanWithNativeScanner: vi.fn(),
}));

afterEach(() => {
  cleanup();
  vi.resetAllMocks();
});

it('sends a native scan result to the latest handler without restarting the camera', async () => {
  let finishScan!: (value: string) => void;
  vi.mocked(scanWithNativeScanner).mockReturnValue(new Promise((resolve) => {
    finishScan = resolve;
  }));
  const original = vi.fn();
  const latest = vi.fn();
  const onCancel = vi.fn();
  const view = render(<QrScanner onResult={original} onCancel={onCancel} />);
  view.rerender(<QrScanner onResult={latest} onCancel={onCancel} />);

  await act(() => finishScan('scan result'));

  expect(latest).toHaveBeenCalledWith('scan result');
  expect(original).not.toHaveBeenCalled();
  expect(scanWithNativeScanner).toHaveBeenCalledTimes(1);
});

describe('the camera-free scanner surface', () => {
  it('disables a second photo while the first is being read', () => {
    render(
      <QrScannerView phase="busy" error="" canTakePhoto onCancel={() => {}} onPhoto={() => {}} />,
    );
    expect(screen.getByRole('button', { name: 'Reading…' })).toBeDisabled();
  });
});
