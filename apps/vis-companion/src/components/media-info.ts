import { artifactMedia, attachmentBytes } from '../lib/artifacts';

/**
 * Where a clip opens: on its FIRST FRAME, never on a grey plate. WebKit (iOS
 * Safari and the app's own web view) decodes nothing of a `blob:` clip before
 * play, `preload="auto"` included, but a media-fragment start makes it seek and
 * the seek paints that frame. `#t=0` is a no-op there, hence the millisecond. A
 * `data:` address cannot carry the fragment (WebKit then refuses the whole
 * source), and an address that already names a fragment keeps its own.
 */
export function clipTeaserSrc(src: string): string {
  if (src.startsWith('data:') || src.includes('#')) return src;
  return `${src}#t=0.001`;
}

/**
 * `mm:ss`, or `h:mm:ss` once a recording passes the hour — a meeting is measured
 * in hours, and `72:14` is not a time anybody reads.
 */
export function clockTime(seconds: number): string {
  if (!Number.isFinite(seconds) || seconds <= 0) return '0:00';
  const whole = Math.floor(seconds);
  const secs = String(whole % 60).padStart(2, '0');
  const mins = Math.floor(whole / 60) % 60;
  const hours = Math.floor(whole / 3600);
  return hours > 0 ? `${hours}:${String(mins).padStart(2, '0')}:${secs}` : `${mins}:${secs}`;
}

/**
 * `3 images · 1.2MB` — what a gallery is, said once under it.
 *
 * The weight is claimed only when every picture reported one: a partial total
 * is a wrong number, not a smaller one.
 */
export function mediaSummary(pictures: { size?: number }[]): string {
  const things = `${pictures.length} ${pictures.length === 1 ? 'image' : 'images'}`;
  const total = pictures.every((picture) => typeof picture.size === 'number')
    ? attachmentBytes(pictures.reduce((sum, picture) => sum + (picture.size ?? 0), 0))
    : '';
  return total ? `${things} · ${total}` : things;
}

/** `PNG · 287KB` — the right half of a plate's caption, spelled the same way
 *  for a picture the human sent and one the model produced. */
export function mediaMeta(item: { filename?: string; media_type?: string; size?: number; duration?: number }): string {
  const duration = item.duration;
  return [
    item.media_type === 'audio/mp4' ? 'M4A' : artifactMedia(item),
    attachmentBytes(item.size),
    duration !== undefined && Number.isFinite(duration) && duration > 0 ? clockTime(duration) : '',
  ].filter(Boolean).join(' · ');
}
