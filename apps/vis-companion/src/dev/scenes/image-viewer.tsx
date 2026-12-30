import { useEffect } from 'react';
import { ImageViewer } from '@/components/ImageViewer/ImageViewer';

const frame = () => new Promise<void>((resolve) => setTimeout(resolve, 80));

/** A picture drawn in place, so the scene needs no file. */
function picture(label: string, fill: string) {
  const svg = `<svg xmlns="http://www.w3.org/2000/svg" width="780" height="1600"><rect width="780" height="1600" fill="${fill}"/><text x="390" y="800" font-size="72" text-anchor="middle" font-family="monospace">${label}</text></svg>`;
  return `data:image/svg+xml;utf8,${encodeURIComponent(svg)}`;
}

const PICTURES = [1, 2, 3, 4, 5].map((n) => ({ src: picture(`page ${n}`, n % 2 ? '#e9e2d6' : '#d6dee9'), name: `dbg2-${n}-reopen.png` }));

/** The full-screen picture viewer. States: gallery, edit. */
export function ImageViewerScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void (async () => {
      await frame();
      await frame();
      ready();
    })();
  }, [ready, state]);
  if (state === 'edit')
    return <ImageViewer src={PICTURES[0].src} name="capture.png" onApply={() => undefined} onClose={() => undefined} />;
  return <ImageViewer src={PICTURES[3].src} name={PICTURES[3].name} pictures={PICTURES} at={3} onClose={() => undefined} />;
}
