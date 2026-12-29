import { downloadArtifact } from './artifact-share';
import { shellHost } from './host';

// Region capture and the newer picker options are missing in the DOM types.
type CropWindow = Window & { CropTarget?: { fromElement(element: Element): Promise<object> } };
type CropTrack = MediaStreamTrack & { cropTo?(target: object): Promise<void> };
type TabOptions = DisplayMediaStreamOptions & {
  preferCurrentTab: boolean;
  selfBrowserSurface: 'include';
  surfaceSwitching: 'exclude';
  monitorTypeSurfaces: 'exclude';
};

const tabOnly: TabOptions = {
  video: { displaySurface: 'browser' },
  audio: false,
  preferCurrentTab: true,
  selfBrowserSurface: 'include',
  surfaceSwitching: 'exclude',
  monitorTypeSurfaces: 'exclude',
};
const CONSENT_MS = 60_000;
const FRAME_MS = 10_000;
const SAMPLES = [0.02, 0.25, 0.5, 0.75, 0.98];
const WRONG_SURFACE = 'Could not capture only this page. Choose this tab, not a window, a screen or another tab.';

const canceled = (message: string) => new DOMException(message, 'AbortError');

function cropTargets() {
  const host: CropWindow = window;
  return shellHost() === 'web' && typeof navigator.mediaDevices?.getDisplayMedia === 'function'
    ? host.CropTarget : undefined;
}

export function canCaptureBrowserPage(): boolean {
  return typeof cropTargets()?.fromElement === 'function';
}

/** The crop is a rectangle of the tab, so anything above the frame would be in the picture. */
function isUncovered(frame: HTMLIFrameElement): boolean {
  const { left, top, width, height } = frame.getBoundingClientRect();
  return frame.isConnected && width > 0 && height > 0 && SAMPLES.every((x) => SAMPLES.every((y) =>
    document.elementFromPoint(left + width * x, top + height * y) === frame));
}

/**
 * Save a PNG of the visible Browser frame. Call it directly from a click: the browser asks for
 * consent. It rejects with an `AbortError` when the user refuses or stops sharing.
 */
export async function captureBrowserPage(frame: HTMLIFrameElement): Promise<void> {
  const targets = cropTargets();
  if (!targets || !canCaptureBrowserPage()) {
    throw new Error('Page capture needs Chrome or Edge on a computer, over HTTPS.');
  }
  const source = frame.src;
  const tracks: MediaStreamTrack[] = [];
  const video = document.createElement('video');
  const ending = new AbortController();
  const { signal } = ending;
  const stopped = new Promise<never>((_, reject) => {
    signal.addEventListener('abort', () => reject(signal.reason), { once: true });
  });
  stopped.catch(() => undefined);
  const release = () => { for (const track of tracks.splice(0)) track.stop(); };
  const limit = (ms: number) => window.setTimeout(
    () => ending.abort(new Error('The capture took too long. Try again and choose this tab.')), ms);
  let timer = limit(CONSENT_MS);

  async function wait<T>(work: Promise<T>): Promise<T> {
    const value = await Promise.race([work, stopped]);
    signal.throwIfAborted();
    if (frame.src !== source) throw new Error('The page changed. Wait for it to load and try again.');
    if (!isUncovered(frame)) throw new Error('Keep the page fully visible, with nothing over it, and try again.');
    return value;
  }

  frame.addEventListener('load', () => {
    ending.abort(new Error('The page changed. Wait for it to load and try again.'));
  }, { signal });
  document.addEventListener('visibilitychange', () => {
    if (document.visibilityState !== 'visible') {
      ending.abort(new Error('The page was hidden. Keep this tab open and choose it.'));
    }
  }, { signal });

  try {
    // The first call, while the click still counts as user activation.
    const request = navigator.mediaDevices.getDisplayMedia(tabOnly).then((stream) => {
      tracks.push(...stream.getTracks());
      // A prompt cannot be aborted. Stop a grant that arrives too late.
      if (signal.aborted) release();
      return stream;
    }, (cause: unknown) => {
      throw cause instanceof DOMException && cause.name === 'NotAllowedError'
        ? canceled('Capture was not allowed. To save a PNG, choose this tab and allow it.')
        : new Error('Could not start the capture. Try again and choose this tab.');
    });
    const stream = await wait(request);
    window.clearTimeout(timer);
    timer = limit(FRAME_MS);

    const track: CropTrack | undefined = stream.getVideoTracks()[0];
    if (!track?.cropTo || track.getSettings().displaySurface !== 'browser') throw new Error(WRONG_SURFACE);
    track.addEventListener('ended', () => {
      ending.abort(canceled('Sharing stopped before the capture. Try again.'));
    }, { signal });
    const target = await wait(targets.fromElement(frame));
    // Rejects for another tab. Read no frame before the crop holds.
    await wait(track.cropTo(target).catch(() => { throw new Error(WRONG_SURFACE); }));

    video.muted = true;
    video.srcObject = stream;
    const painted = new Promise<void>((resolve) => { video.requestVideoFrameCallback(() => resolve()); });
    await wait(Promise.all([painted, video.play()]));

    const canvas = document.createElement('canvas');
    canvas.width = video.videoWidth;
    canvas.height = video.videoHeight;
    const context = canvas.getContext('2d');
    if (!context || !canvas.width || !canvas.height) throw new Error('Could not read the page image. Try again.');
    context.drawImage(video, 0, 0);
    release();
    const png = await wait(new Promise<Blob | null>((resolve) => canvas.toBlob(resolve, 'image/png')));
    if (!png) throw new Error('Could not save the page image. Try again.');
    // No address in the name: it can hold a token.
    downloadArtifact(png, `browser-page-${new Date().toISOString().replace(/[:.]/g, '-')}.png`);
  } finally {
    window.clearTimeout(timer);
    ending.abort();
    release();
    video.srcObject = null;
  }
}
