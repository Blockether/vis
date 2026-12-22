import { expect, it, vi } from 'vitest';
import { downloadSharedFile } from './shared-download';

const ticket = 'a'.repeat(32);
const selection = 'b'.repeat(32);

it('redeems once with the same project and listing and preserves the exact bytes', async () => {
  const request = vi.fn().mockResolvedValueOnce({ ticket }).mockResolvedValueOnce({ base64: 'AP8=' });
  const result = await downloadSharedFile(request, 'analytics', 'x.txt', selection, new AbortController().signal);
  expect(request.mock.calls).toEqual([
    ['analytics', { prepare: { path: 'x.txt', selection } }],
    ['analytics', { redeem: { ticket, selection } }],
  ]);
  expect(result.size).toBe(2);
  expect(result.type).toBe('application/octet-stream');
});

it.each([1, 2])('stops at denial on request %i', async step => {
  const request = vi.fn().mockResolvedValue({ denied: true });
  if (step === 2) request.mockResolvedValueOnce({ ticket });
  await expect(downloadSharedFile(request, 'p', 'f', selection, new AbortController().signal)).rejects.toMatchObject({ status: 403 });
  expect(request).toHaveBeenCalledTimes(step);
});

it.each([1, 2])('drops late replies after disconnect on request %i', async step => {
  const controller = new AbortController();
  const request = vi.fn().mockImplementation(async () => {
    controller.abort();
    return step === 1 ? { ticket } : { base64: 'NDI=' };
  });
  if (step === 2) request.mockResolvedValueOnce({ ticket });
  await expect(downloadSharedFile(request, 'p', 'f', selection, controller.signal)).rejects.toThrow();
  expect(request).toHaveBeenCalledTimes(step);
});

it.each([{ ticket: '' }, { ticket: 1 }, { ticket, denied: true }])('rejects invalid ticket %j', async reply => {
  const request = vi.fn().mockResolvedValue(reply);
  await expect(downloadSharedFile(request, 'p', 'f', selection, new AbortController().signal)).rejects.toThrow();
  expect(request).toHaveBeenCalledTimes(1);
});

it.each(['#', 'YQ', 'YR==', null])('rejects malformed bytes %j', async base64 => {
  const request = vi.fn().mockResolvedValueOnce({ ticket }).mockResolvedValueOnce({ base64 });
  await expect(downloadSharedFile(request, 'p', 'f', selection, new AbortController().signal)).rejects.toThrow();
});
