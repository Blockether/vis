import type { ReviewFile } from '../lib/gateway';

const IMAGE = /\.(?:png|jpe?g|gif|webp|avif)$/i;
const AUDIO = /\.(?:mp3|wav|m4a|aac|ogg|oga|opus|flac)$/i;
const VIDEO = /\.(?:mp4|webm|mov|ogv|m4v)$/i;

type Kind = 'image' | 'audio' | 'video';

function Preview({ address, label, kind }: { address: string; label: string; kind: Kind }) {
  if (!/^data:(image|audio|video)\/[a-z0-9]+;base64,/.test(address)) return null;
  return (
    <figure className="min-w-0 flex-1 border border-edge p-2 text-sm">
      <figcaption className="mb-1 truncate text-dialog-hint">{label}</figcaption>
      {kind === 'image' ? <img src={address} alt={label} className="max-h-96 max-w-full object-contain" />
        : kind === 'audio' ? <audio src={address} controls aria-label={label} className="w-full" />
        : <video src={address} controls aria-label={label} className="max-h-96 w-full" />}
    </figure>
  );
}

export function SessionReviewMedia({ file, open, onToggle }: {
  file: ReviewFile;
  open: boolean;
  onToggle: () => void;
}) {
  const { path, before_url: before, after_url: after } = file;
  const kind = IMAGE.test(path) ? 'image' : AUDIO.test(path) ? 'audio' : VIDEO.test(path) ? 'video' : undefined;
  if (!kind || !(before || after || file.preview_note)) return null;
  return (
    <details open={open} className="border-b border-edge px-2 py-1" data-review-media>
      <summary className="cursor-pointer text-sm" onClick={(event) => { event.preventDefault(); onToggle(); }}>Media preview</summary>
      {open && <div className="grid gap-2 py-1 sm:grid-cols-2">
        {file.preview_note && <p className="text-sm text-dialog-hint">{file.preview_note}</p>}
        {before && <Preview address={before} label={`Before: ${path}`} kind={kind} />}
        {after && <Preview address={after} label={`After: ${path}`} kind={kind} />}
      </div>}
    </details>
  );
}
