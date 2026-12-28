// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { pointing } from '../test-pointer';
import { QrImagePicker } from './QrScanner';

// A version 1 QR encoding "VIS", generated with Core Image. Only canvas and
// bitmap loading are simulated. The production decoder reads the pixels.
function qrPixels() {
  const rows = [0x1fce7f, 0x104441, 0x17515d, 0x175f5d, 0x17595d, 0x105641, 0x1fd57f, 0x1400, 0x17ce7c, 0x1693ce, 0x6d56a, 0x1b7c4, 0x2f925, 0x1926, 0x1fca97, 0x105c36, 0x175694, 0x175bc8, 0x175960, 0x104fc9, 0x1fd124];
  const width = 29 * 5;
  const data = new Uint8ClampedArray(width * width * 4).fill(255);
  rows.forEach((row, y) => {
    for (let x = 0; x < 21; x++) {
      if (!(row & (1 << (20 - x)))) continue;
      for (let i = 0; i < 25; i++) {
        const offset = ((20 + y * 5 + Math.floor(i / 5)) * width + 20 + x * 5 + i % 5) * 4;
        data.fill(0, offset, offset + 3);
      }
    }
  });
  return { width, height: width, data };
}

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

it.each(['paste', 'drop', 'file'])('reads a desktop QR by %s without opening the camera', async method => {
  pointing('fine');
  const pixels = qrPixels();
  const close = vi.fn();
  const bitmap = vi.fn(async () => ({ ...pixels, close }));
  vi.stubGlobal('createImageBitmap', bitmap);
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue({
    drawImage: vi.fn(), getImageData: () => pixels,
  } as unknown as CanvasRenderingContext2D);
  const onResult = vi.fn();
  const view = render(<QrImagePicker onResult={onResult} onCancel={vi.fn()} />);
  const region = screen.getByRole('region', { name: 'Paste or Drop Image' });
  expect(view.container.querySelector('video')).toBeNull();
  const files = [new File(['qr'], 'screen.png', { type: 'image/png' })];
  if (method === 'paste') fireEvent.paste(document, { clipboardData: { files } });
  if (method === 'drop') fireEvent.drop(region, { dataTransfer: { files } });
  if (method === 'file') fireEvent.change(screen.getByLabelText('QR code image'), { target: { files } });
  await vi.waitFor(() => expect(onResult).toHaveBeenCalledWith('VIS'));
  expect(bitmap).toHaveBeenCalledWith(files[0]);
  expect(close).toHaveBeenCalledOnce();
});

it('keeps the picker open when an image cannot be read', async () => {
  pointing('fine');
  vi.stubGlobal('createImageBitmap', vi.fn().mockRejectedValue(new Error('Invalid image')));
  render(<QrImagePicker onResult={vi.fn()} onCancel={vi.fn()} />);
  const files = [new File(['broken'], 'bad.png', { type: 'image/png' })];
  fireEvent.paste(document, { clipboardData: { files } });
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not read');
  expect(screen.queryByRole('button', { name: 'Use camera' })).toBeNull();
});
