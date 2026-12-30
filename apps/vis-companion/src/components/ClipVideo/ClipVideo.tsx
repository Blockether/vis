import { useEffect, useState, type VideoHTMLAttributes } from 'react';
import { fetchArtifact } from '@/lib/artifact-fetch';
import { clipTeaserSrc } from '@/lib/media-info';

/**
 * The address a `ClipVideo` plays. A `data:` clip plays from an object URL of its
 * own bytes instead, so it opens on its first frame too; that URL belongs to this
 * clip alone and is revoked with it. Nothing loads before the URL exists, and a
 * clip that cannot have one still plays from its `data:` address.
 */
function useClipSrc(src: string): string | undefined {
  const inline = src.startsWith('data:');
  const [local, setLocal] = useState<{ from: string; url: string } | null>(null);
  useEffect(() => {
    if (!inline) return;
    let alive = true;
    let made = '';
    void (async () => {
      try {
        const blob = await (await fetchArtifact(src)).blob();
        if (!alive) return;
        made = URL.createObjectURL(blob);
        setLocal({ from: src, url: made });
      } catch {
        if (alive) setLocal({ from: src, url: src });
      }
    })();
    return () => {
      alive = false;
      if (made) URL.revokeObjectURL(made);
    };
  }, [inline, src]);
  if (!inline) return clipTeaserSrc(src);
  return local?.from === src ? clipTeaserSrc(local.url) : undefined;
}

/**
 * A `<video>` that opens on its first frame; see `clipTeaserSrc`. It always plays
 * inline and preloads, because desktop Safari also stops at `metadata` on a grey
 * plate. Everything else a `<video>` takes passes through.
 */
export function ClipVideo({
  src,
  ...props
}: Omit<VideoHTMLAttributes<HTMLVideoElement>, 'src'> & { src: string }) {
  const shown = useClipSrc(src);
  return <video {...props} src={shown} playsInline preload="auto" />;
}
