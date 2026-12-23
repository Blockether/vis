// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import { NativeRecorder } from './NativeRecorder';

const original = Object.getOwnPropertyDescriptor(navigator, 'mediaDevices');
afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  if (original) Object.defineProperty(navigator, 'mediaDevices', original);
  else Reflect.deleteProperty(navigator, 'mediaDevices');
});

function device() {
  const mic = Object.assign(new EventTarget(), { stop: vi.fn() });
  const camera = Object.assign(new EventTarget(), { stop: vi.fn() });
  const addTrack = vi.fn();
  const display = { getTracks: () => [camera], addTrack };
  const input = { getTracks: () => [mic], getAudioTracks: () => [mic] };
  const getUserMedia = vi.fn().mockResolvedValue(input);
  const getDisplayMedia = vi.fn().mockResolvedValue(display);
  Object.defineProperty(navigator, 'mediaDevices', { configurable: true, value: { getUserMedia, getDisplayMedia } });
  const processor = { connect: vi.fn(), onaudioprocess: vi.fn() };
  const close = vi.fn(async () => {});
  vi.stubGlobal('AudioContext', class {
    state = 'running';
    sampleRate = 48000;
    resume = vi.fn();
    close = close;
    createMediaStreamSource = () => ({ connect: vi.fn() });
    createAnalyser = () => ({ fftSize: 64, getFloatTimeDomainData: (array: Float32Array) => array.fill(0.25) });
    createScriptProcessor = () => processor;
  });
  const supported = vi.fn((type: string) => type === 'video/mp4');
  vi.stubGlobal('MediaRecorder', class {
    static isTypeSupported = supported;
    state = 'inactive';
    ondataavailable = vi.fn();
    onstop = vi.fn();
    start() { this.state = 'recording'; }
    stop() {
      this.state = 'inactive';
      this.ondataavailable({ data: new Blob(['video']) });
      this.onstop();
    }
  });
  const revoke = vi.fn();
  vi.stubGlobal('URL', class extends URL {
    static createObjectURL = () => 'blob:recording';
    static revokeObjectURL = revoke;
  });
  const props = { trigger: { current: null as null | ((kind: 'audio' | 'camera' | 'screen') => void) }, audio: true, video: true, disabled: false, onFile: vi.fn().mockResolvedValue(null), onBusy: vi.fn(), onError: vi.fn() };
  return { props, mic, camera, processor, addTrack, revoke, getUserMedia, getDisplayMedia, supported, input, close };
}

function press(name: string) {
  fireEvent.click(screen.getByRole('button', { name }));
}

it('attaches a compact M4A for native audio when AAC is available', async () => {
  const { props, supported } = device();
  supported.mockReturnValue(true);
  render(<NativeRecorder {...props} compactAudio />);
  act(() => props.trigger.current?.('audio'));
  await screen.findByRole('timer');
  press('Stop recording');
  await screen.findByText('Attach recording');
  press('Attach recording');
  expect(props.onFile.mock.calls[0][0]).toMatchObject({ type: 'audio/mp4', name: expect.stringMatching(/\.m4a$/) });
});

it('previews mono PCM WAV and only sends a file on Attach', async () => {
  const { props, processor, mic, close, revoke } = device();
  render(<NativeRecorder {...props} video={false} />);
  expect(screen.queryByRole('button', { name: /camera|screen/ })).toBeNull();
  act(() => props.trigger.current?.('audio'));
  expect(screen.queryByRole('dialog')).toBeNull();
  await screen.findByRole('timer');
  processor.onaudioprocess({ inputBuffer: { getChannelData: () => new Float32Array([-1, 0, 1]) } });
  await waitFor(() => expect(screen.getByRole('timer').parentElement?.querySelector('rect:last-child')?.getAttribute('height')).toBe('21'));
  press('Stop recording');
  await screen.findByText('Attach recording');
  expect(mic.stop).toHaveBeenCalledOnce();
  expect(close).toHaveBeenCalledOnce();
  expect(props.onFile).not.toHaveBeenCalled();
  expect(document.querySelector('audio')?.src).toBe('blob:recording');
  press('Attach recording');
  const file: File = props.onFile.mock.calls[0][0];
  expect(file.type).toBe('audio/wav');
  expect(file.name).toMatch(/\.wav$/);
  const bytes = await new Promise<ArrayBuffer>((resolve) => {
    const reader = new FileReader();
    reader.onload = () => resolve(reader.result as ArrayBuffer);
    reader.readAsArrayBuffer(file);
  });
  expect(new TextDecoder().decode(bytes.slice(0, 4))).toBe('RIFF');
  expect(new DataView(bytes).getUint32(24, true)).toBe(48000);
  expect([...new Int16Array(bytes, 44)]).toEqual([-32768, 0, 32767]);
  await waitFor(() => expect(revoke).toHaveBeenCalledWith('blob:recording'));
  expect(props.onBusy.mock.calls).toEqual([[true], [false]]);
});

it('adds the microphone to screen video and finishes when sharing ends', async () => {
  const { props, mic, camera, addTrack, getDisplayMedia } = device();
  render(<NativeRecorder {...props} audio={false} />);
  expect(screen.queryByRole('button', { name: 'Record audio' })).toBeNull();
  act(() => props.trigger.current?.('screen'));
  expect(screen.queryByRole('dialog')).toBeNull();
  await screen.findByRole('timer');
  expect(getDisplayMedia).toHaveBeenCalledWith({ video: true, audio: false });
  expect(addTrack).toHaveBeenCalledWith(mic);
  camera.dispatchEvent(new Event('ended'));
  await screen.findByText('Attach recording');
  expect(camera.stop).toHaveBeenCalledOnce();
  expect(mic.stop).toHaveBeenCalledOnce();
  expect(document.querySelector('video')?.src).toBe('blob:recording');
  press('Attach recording');
  await waitFor(() => expect(props.onFile).toHaveBeenCalledWith(expect.objectContaining({ type: 'video/mp4', size: 5 })));
});

it('stops at the WAV limit and keeps a failed attachment available for retry', async () => {
  const { props, processor } = device();
  props.onFile.mockRejectedValueOnce(new Error('Model unavailable'));
  render(<NativeRecorder {...props} maxAudioBytes={48} />);
  act(() => props.trigger.current?.('audio'));
  await screen.findByRole('timer');
  processor.onaudioprocess({ inputBuffer: { getChannelData: () => new Float32Array([1, 0, -1]) } });
  await screen.findByText('Attach recording');
  press('Attach recording');
  await screen.findByText('Model unavailable');
  expect(props.onFile).toHaveBeenCalledWith(expect.objectContaining({ size: 48 }));
  press('Attach recording');
  await waitFor(() => expect(props.onBusy).toHaveBeenLastCalledWith(false));
  expect(props.onFile.mock.calls[0][0]).toBe(props.onFile.mock.calls[1][0]);
});

it('uses a wider video pane and keeps the stop icon beside its label', async () => {
  const { props } = device();
  render(<NativeRecorder {...props} />);
  act(() => props.trigger.current?.('camera'));
  const stop = await screen.findByRole('button', { name: 'Stop recording' });
  expect(stop.classList.contains('inline-flex')).toBe(true);
  expect(screen.getByRole('dialog').parentElement?.classList.contains('sm:max-w-2xl')).toBe(true);
  expect(screen.getByRole('timer').parentElement?.querySelector('svg')?.getAttribute('preserveAspectRatio')).toBe('none');
});

it('cancels a camera recording without emitting a file', async () => {
  const { props, mic, getUserMedia } = device();
  render(<NativeRecorder {...props} />);
  act(() => props.trigger.current?.('camera'));
  expect(screen.queryByRole('dialog')).toBeNull();
  await screen.findByRole('timer');
  expect(getUserMedia).toHaveBeenCalledWith({ audio: true, video: true });
  press('Cancel');
  expect(mic.stop).toHaveBeenCalledOnce();
  expect(props.onFile).not.toHaveBeenCalled();
  expect(props.onBusy).toHaveBeenLastCalledWith(false);
});

it('releases late permission grants after unmount', async () => {
  const { props, getUserMedia, input, mic } = device();
  let grant!: (stream: typeof input) => void;
  const pending = new Promise<typeof input>((resolve) => { grant = resolve; });
  getUserMedia.mockReturnValue(pending);
  const view = render(<NativeRecorder {...props} />);
  act(() => props.trigger.current?.('audio'));
  view.unmount();
  await act(async () => grant(input));
  expect(mic.stop).toHaveBeenCalledOnce();
  expect(props.onBusy).toHaveBeenLastCalledWith(false);
  expect(props.onError).not.toHaveBeenCalled();
});

it('checks MP4 support before prompting and releases the screen on microphone denial', async () => {
  const { props, camera, getUserMedia, supported } = device();
  supported.mockReturnValueOnce(false);
  render(<NativeRecorder {...props} />);
  act(() => props.trigger.current?.('camera'));
  await waitFor(() => expect(props.onError).toHaveBeenCalledWith(expect.stringContaining('MP4')));
  expect(getUserMedia).not.toHaveBeenCalled();
  getUserMedia.mockRejectedValue(new DOMException('Denied', 'NotAllowedError'));
  props.onError.mockClear();
  act(() => props.trigger.current?.('screen'));
  await waitFor(() => expect(camera.stop).toHaveBeenCalledOnce());
  expect(props.onBusy).toHaveBeenLastCalledWith(false);
  // User report: "Recording permission denied." stood over the composer. A denial is
  // the person's own answer, so the recorder ends without a notice.
  expect(props.onError).not.toHaveBeenCalled();
});

it('lets the user leave the audio dialog without releasing the microphone', async () => {
  const { props, mic, getUserMedia } = device();
  render(<NativeRecorder {...props} />);
  act(() => props.trigger.current?.('audio'));
  await screen.findByRole('timer');
  press('Minimize recording');
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(mic.stop).not.toHaveBeenCalled();
  press('Recording audio');
  await screen.findByRole('timer');
  expect(getUserMedia).toHaveBeenCalledOnce();
  press('Cancel');
  await waitFor(() => expect(mic.stop).toHaveBeenCalledOnce());
});
