import { expect, it, vi } from 'vitest';
import { DictationSocket } from './dictation-socket';

function setup() {
  const audio: number[] = [];
  let buffered = 0;
  const socket = {
    readyState: 1,
    close: vi.fn(),
    onmessage: (_: MessageEvent) => {},
    onclose: () => {},
    send(value: string | Int16Array) {
      if (typeof value !== 'string') {
        audio.push(...value);
        buffered += value.length;
        return;
      }
      const { sample_offset, final } = JSON.parse(value);
      expect(sample_offset).toBeLessThanOrEqual(buffered);
      if (final) buffered -= sample_offset;
      queueMicrotask(() => socket.onmessage(new MessageEvent('message', {
        data: JSON.stringify({ sample_offset, final, text: final ? 'done' : 'draft', speech_detected: true }),
      })));
    },
  };
  const open = vi.fn(async () => socket as unknown as WebSocket);
  return { audio, open, socket, stream: new DictationSocket(open) };
}

it('keeps samples beyond a pause on the same socket and never uploads them twice', async () => {
  const { audio, open, stream } = setup();
  const reading = stream.preview(new Int16Array([1, 2, 3, 4]), 0);
  const cut = stream.final(new Int16Array([1, 2, 3]));
  expect(await reading).toBe('draft');
  expect((await cut).text).toBe('done');
  await stream.preview(new Int16Array([4, 5]), 0);
  await stream.final(new Int16Array([4, 5, 6]));
  expect(audio).toEqual([1, 2, 3, 4, 5, 6]);
  expect(open).toHaveBeenCalledOnce();
  stream.close();
});

it('does not reopen or replay acknowledged samples after a disconnect', async () => {
  const { audio, open, socket, stream } = setup();
  await stream.preview(new Int16Array([7]), 0);
  socket.onclose();
  await expect(stream.final(new Int16Array([7, 8]))).rejects.toThrow();
  expect(audio).toEqual([7]);
  expect(open).toHaveBeenCalledOnce();
});

it('opens before the first frame and releases an unused connection', async () => {
  const { audio, open, socket, stream } = setup();
  expect(open).toHaveBeenCalledOnce();
  stream.close();
  await vi.waitFor(() => expect(socket.close).toHaveBeenCalledOnce());
  expect(audio).toEqual([]);
});
