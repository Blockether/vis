import { describe, expect, it } from 'vitest';
import { clipTeaserSrc, mediaMeta, mediaSummary } from '@/lib/media-info';

describe("the gallery's own line", () => {
  it('counts what it holds', () => {
    expect(mediaSummary([{ size: 1 }])).toBe('1 image · 1B');
    expect(mediaSummary([{ size: 1024 }, { size: 1024 }])).toBe('2 images · 2.0KB');
  });

  // A weight that only some of the pictures reported is a WRONG number, not a
  // smaller one, so the line simply does not claim one.
  it('claims a weight only when every picture reported one', () => {
    expect(mediaSummary([{ size: 1024 }, {}])).toBe('2 images');
  });
});

describe("a plate's caption", () => {
  it('names the format from the file, then its weight', () => {
    expect(mediaMeta({ filename: 'shot.png', size: 8 })).toBe('PNG · 8B');
    expect(mediaMeta({ media_type: 'image/webp' })).toBe('WEBP');
  });
});

// Regression, issue vis_session_id#83d1d828-d2a1-45b2-bbdc-4a5fea1ec354: iOS painted a
// clip as a grey plate until it played; a seek to its first frame paints that frame.
describe('clipTeaserSrc', () => {
  it('opens a clip on its first frame without breaking inline or named sources', () => {
    expect(clipTeaserSrc('blob:vis/1')).toBe('blob:vis/1#t=0.001');
    expect(clipTeaserSrc('https://gateway.example.com/clip.mp4')).toBe(
      'https://gateway.example.com/clip.mp4#t=0.001',
    );
    expect(clipTeaserSrc('data:video/mp4;base64,AAAA')).toBe('data:video/mp4;base64,AAAA');
    expect(clipTeaserSrc('blob:vis/1#t=4')).toBe('blob:vis/1#t=4');
  });
});
