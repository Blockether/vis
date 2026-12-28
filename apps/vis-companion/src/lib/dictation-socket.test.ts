import { expect, it, onTestFinished, vi } from 'vitest';
import { DictationSocket } from './dictation-socket';

function setup() {
  const audio: number[] = [];
  const finals: number[] = [];
  const socket = {
    readyState: 1,
    close: vi.fn(),
    onmessage: (_: MessageEvent) => {},
    onclose: () => {},
    send(value: string | Int16Array) {
      if (typeof value === 'string') finals.push(JSON.parse(value).sample_offset);
      else audio.push(...value);
    },
  };
  const reply = (sample_offset: number, final: boolean, text: string) =>
    socket.onmessage(new MessageEvent('message', {
      data: JSON.stringify({ sample_offset, final, text, speech_detected: true }),
    }));
  const open = vi.fn(async () => socket as unknown as WebSocket);
  const show = vi.fn();
  return { audio, finals, open, reply, show, socket, stream: new DictationSocket(open, show) };
}

it('sends audio without waiting for text and shows text as it comes', async () => {
  const { audio, reply, show, stream } = setup();
  stream.push(new Int16Array([1, 2]), 0);
  stream.push(new Int16Array([3]), 2);
  stream.push(new Int16Array([4]), 3);
  await vi.waitFor(() => expect(audio).toEqual([1, 2, 3, 4]));
  expect(show).not.toHaveBeenCalled();
  reply(3, false, 'Dzień');
  reply(4, false, 'Dzień dobry');
  expect(show.mock.calls).toEqual([['Dzień', 3], ['Dzień dobry', 4]]);
});

it('drops text of a phrase that a final replaces and keeps samples beyond the pause', async () => {
  const { audio, finals, open, reply, show, stream } = setup();
  stream.push(new Int16Array([1, 2, 3, 4]), 0);
  const cut = stream.final(new Int16Array([1, 2, 3]));
  await vi.waitFor(() => expect(finals).toEqual([3]));
  reply(4, false, 'late');
  reply(3, true, 'done');
  expect((await cut).text).toBe('done');
  expect(show).not.toHaveBeenCalled();
  // Sample 4 is already on the gateway.
  stream.push(new Int16Array([5]), 1);
  const last = stream.final(new Int16Array([4, 5, 6]));
  await vi.waitFor(() => expect(finals).toEqual([3, 3]));
  reply(3, true, 'end');
  expect((await last).text).toBe('end');
  expect(audio).toEqual([1, 2, 3, 4, 5, 6]);
  expect(open).toHaveBeenCalledOnce();
});

it('connects again after a disconnect and sends all audio without a reply', async () => {
  vi.useFakeTimers();
  onTestFinished(() => { vi.useRealTimers(); });
  const { audio, finals, open, reply, socket, stream } = setup();
  stream.push(new Int16Array([1, 2, 3]), 0);
  const cut = stream.final(new Int16Array([1, 2]));
  await vi.advanceTimersByTimeAsync(0);
  expect([audio, finals]).toEqual([[1, 2, 3], [2]]);
  socket.onclose();
  stream.push(new Int16Array([4]), 1);
  audio.length = finals.length = 0;
  await vi.advanceTimersByTimeAsync(1000);
  expect(open).toHaveBeenCalledTimes(2);
  expect([audio, finals]).toEqual([[1, 2, 3, 4], [2]]);
  reply(2, true, 'done');
  expect((await cut).text).toBe('done');
  expect(stream.isClosed).toBe(false);
});

it('fails the final and later audio when the gateway stays away', async () => {
  vi.useFakeTimers();
  onTestFinished(() => { vi.useRealTimers(); });
  const { open, socket, stream } = setup();
  stream.push(new Int16Array([7]), 0);
  const cut = stream.final(new Int16Array([7])).catch((cause: Error) => cause.message);
  await vi.advanceTimersByTimeAsync(0);
  open.mockRejectedValue(new Error('offline'));
  socket.onclose();
  await vi.advanceTimersByTimeAsync(30_000);
  expect(await cut).toContain('ended before the transcript');
  expect(stream.isClosed).toBe(true);
  expect(() => stream.push(new Int16Array([8]), 0)).toThrow();
});

it('opens before the first frame and releases an unused connection', async () => {
  const { audio, open, socket, stream } = setup();
  expect(open).toHaveBeenCalledOnce();
  stream.close();
  await vi.waitFor(() => expect(socket.close).toHaveBeenCalled());
  expect(audio).toEqual([]);
});
