// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { phone } from '../test-phone';

vi.mock('@capacitor/core');
vi.mock('@capacitor/filesystem', () => ({ Directory: {}, Filesystem: {} }));
vi.mock('@capacitor/share', () => ({ Share: {} }));

import { canCaptureBrowserPage, captureBrowserPage } from './browser-capture';

function browser() {
  const steps: string[] = [];
  const target = {};
  // Detached, so jsdom loads nothing. The browser stand-ins below place it on the page.
  const frame = document.createElement('iframe');
  frame.src = 'https://example.com/?token=secret';
  Object.defineProperty(frame, 'isConnected', { configurable: true, value: true });
  vi.spyOn(frame, 'getBoundingClientRect').mockReturnValue({ left: 10, top: 20, width: 400, height: 300 } as DOMRect);
  const topmost = vi.fn<() => Element | null>(() => frame);
  document.elementFromPoint = topmost;
  const visibility = vi.spyOn(document, 'visibilityState', 'get').mockReturnValue('visible');

  const cropTo = vi.fn(async (_target: object) => { steps.push('crop'); });
  const settings = { displaySurface: 'browser' };
  const track = Object.assign(new EventTarget(), {
    stop: vi.fn(),
    getSettings: () => settings,
    cropTo: cropTo as typeof cropTo | undefined,
  });
  const stream = { getTracks: () => [track], getVideoTracks: () => [track] };
  const getDisplayMedia = vi.fn(async (_options: object) => stream);
  Object.defineProperty(navigator, 'mediaDevices', { configurable: true, value: { getDisplayMedia } });
  const fromElement = vi.fn(async (_element: Element) => target);
  vi.stubGlobal('CropTarget', { fromElement });

  vi.spyOn(HTMLMediaElement.prototype, 'play').mockImplementation(async () => { steps.push('play'); });
  const nextFrame = vi.fn((painted: () => void) => { painted(); return 1; });
  HTMLVideoElement.prototype.requestVideoFrameCallback = nextFrame as never;
  vi.spyOn(HTMLVideoElement.prototype, 'videoWidth', 'get').mockReturnValue(800);
  vi.spyOn(HTMLVideoElement.prototype, 'videoHeight', 'get').mockReturnValue(600);
  const drawImage = vi.fn(() => { steps.push('draw'); });
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue({ drawImage } as never);
  const toBlob = vi.spyOn(HTMLCanvasElement.prototype, 'toBlob')
    .mockImplementation((done) => done(new Blob(['png'], { type: 'image/png' })));
  const create = vi.spyOn(URL, 'createObjectURL').mockReturnValue('blob:page');
  const revoke = vi.spyOn(URL, 'revokeObjectURL').mockImplementation(() => {});
  const click = vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(() => {});
  return {
    steps, target, frame, topmost, visibility, cropTo, settings, track, stream, getDisplayMedia,
    fromElement, nextFrame, drawImage, toBlob, create, revoke, click,
  };
}

afterEach(() => {
  phone.platform = 'web';
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

it('saves a PNG of the cropped frame and releases everything', async () => {
  vi.useFakeTimers();
  const page = browser();
  await captureBrowserPage(page.frame);

  expect(page.getDisplayMedia).toHaveBeenCalledExactlyOnceWith(expect.objectContaining({
    audio: false, preferCurrentTab: true, surfaceSwitching: 'exclude', monitorTypeSurfaces: 'exclude',
  }));
  expect(page.fromElement).toHaveBeenCalledExactlyOnceWith(page.frame);
  expect(page.cropTo).toHaveBeenCalledExactlyOnceWith(page.target);
  // No frame may reach the video before the crop holds.
  expect(page.steps).toEqual(['crop', 'play', 'draw']);
  expect(page.toBlob).toHaveBeenCalledWith(expect.any(Function), 'image/png');
  const link = page.click.mock.instances[0] as HTMLAnchorElement;
  expect(link.download).toMatch(/^browser-page-[\dTZ-]+\.png$/);
  expect(page.track.stop).toHaveBeenCalledOnce();
  vi.runAllTimers();
  expect(page.revoke).toHaveBeenCalledWith('blob:page');
});

it('is available only on the web with region capture', async () => {
  const page = browser();
  expect(canCaptureBrowserPage()).toBe(true);
  phone.platform = 'ios';
  expect(canCaptureBrowserPage()).toBe(false);
  phone.platform = 'web';
  vi.stubGlobal('CropTarget', undefined);
  expect(canCaptureBrowserPage()).toBe(false);
  await expect(captureBrowserPage(page.frame)).rejects.toThrow('Chrome or Edge');
  expect(page.getDisplayMedia).not.toHaveBeenCalled();
});

it.each(['monitor', 'window'])('refuses a shared %s', async (surface) => {
  const page = browser();
  page.settings.displaySurface = surface;
  await expect(captureBrowserPage(page.frame)).rejects.toThrow('Choose this tab');
  expect(page.drawImage).not.toHaveBeenCalled();
  expect(page.track.stop).toHaveBeenCalledOnce();
});

it('refuses another tab and a track that cannot crop', async () => {
  const page = browser();
  page.cropTo.mockRejectedValueOnce(new DOMException('Other tab', 'NotAllowedError'));
  await expect(captureBrowserPage(page.frame)).rejects.toThrow('Choose this tab');
  page.track.cropTo = undefined;
  await expect(captureBrowserPage(page.frame)).rejects.toThrow('Choose this tab');
  expect(page.drawImage).not.toHaveBeenCalled();
  expect(page.track.stop).toHaveBeenCalledTimes(2);
});

it('reports a refused prompt as AbortError', async () => {
  const page = browser();
  page.getDisplayMedia.mockRejectedValueOnce(new DOMException('Permission denied', 'NotAllowedError'));
  await expect(captureBrowserPage(page.frame)).rejects.toMatchObject({ name: 'AbortError' });
  expect(page.create).not.toHaveBeenCalled();
});

type Page = ReturnType<typeof browser>;
it.each<[string, (page: Page) => void, string]>([
  ['the page navigates', (page) => page.frame.dispatchEvent(new Event('load')), 'page changed'],
  ['the address changes', (page) => { page.frame.src = 'https://example.org/'; }, 'page changed'],
  ['the tab hides', (page) => {
    page.visibility.mockReturnValue('hidden');
    document.dispatchEvent(new Event('visibilitychange'));
  }, 'Keep this tab open'],
  ['the frame leaves', (page) => Object.defineProperty(page.frame, 'isConnected', { value: false }), 'fully visible'],
  ['something covers the frame', (page) => page.topmost.mockReturnValue(document.body), 'fully visible'],
  ['the user stops sharing', (page) => page.track.dispatchEvent(new Event('ended')), 'Sharing stopped'],
])('saves nothing when %s', async (_name, change, message) => {
  const page = browser();
  page.nextFrame.mockImplementationOnce((painted) => {
    change(page);
    painted();
    return 1;
  });
  await expect(captureBrowserPage(page.frame)).rejects.toThrow(message);
  expect(page.drawImage).not.toHaveBeenCalled();
  expect(page.create).not.toHaveBeenCalled();
  expect(page.track.stop).toHaveBeenCalledOnce();
});

it('stops a grant that arrives after the timeout', async () => {
  vi.useFakeTimers();
  const page = browser();
  let grant!: (stream: Page['stream']) => void;
  page.getDisplayMedia.mockReturnValueOnce(new Promise((resolve) => { grant = resolve; }));
  await Promise.all([
    expect(captureBrowserPage(page.frame)).rejects.toThrow('took too long'),
    vi.advanceTimersByTimeAsync(60_000),
  ]);
  grant(page.stream);
  await vi.advanceTimersByTimeAsync(0);
  expect(page.track.stop).toHaveBeenCalledOnce();
  expect(page.cropTo).not.toHaveBeenCalled();
});

it('stops the track when no frame arrives', async () => {
  vi.useFakeTimers();
  const page = browser();
  page.nextFrame.mockReturnValueOnce(1);
  await Promise.all([
    expect(captureBrowserPage(page.frame)).rejects.toThrow('took too long'),
    vi.advanceTimersByTimeAsync(10_000),
  ]);
  expect(page.track.stop).toHaveBeenCalledOnce();
  expect(vi.getTimerCount()).toBe(0);
});
