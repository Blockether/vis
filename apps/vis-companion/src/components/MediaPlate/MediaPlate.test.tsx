// @vitest-environment jsdom
import { renderToStaticMarkup } from 'react-dom/server';
import { describe, expect, it } from 'vitest';
import { mediaFrameClass } from '@/lib/media-frame';
import { MediaPlate } from '@/components/MediaPlate/MediaPlate';

/** The frame element of a rendered plate/tile, class list and all. */
const frame = (html: string) => /<div class="([^"]*)"/u.exec(html)?.[1] ?? '';

// Regression, iOS scroll jump: the box a picture occupies is decided before
// anyone knows what is in it, so the pulse, the picture and the failure notice
// all have to reserve the SAME rectangle. It used to be spelled at the call
// site once per state; now it is spelled by the plate, once.
describe('MediaPlate', () => {
  // User report: a wide or tall screenshot stood in the 4:3 reservation between two
  // bands of empty mat. When its size is known, the frame takes the ratio and the width
  // of the picture, and keeps every class.
  it("fits the frame of a known picture to the picture, and nothing else", () => {
    const plate = (size?: { width: number; height: number }) =>
      renderToStaticMarkup(
        <MediaPlate name="shot.png" meta="PNG · 8B" size={size}>
          <div />
        </MediaPlate>,
      );
    expect(frame(plate({ width: 851, height: 332 }))).toBe(mediaFrameClass);
    const tall = plate({ width: 390, height: 844 });
    expect(tall).toContain('style="aspect-ratio:390 / 844;width:min(100%, 390px, calc(min(75%, 60svh) * 390 / 844))"');
    expect(plate()).not.toContain('style=');
  });
});
