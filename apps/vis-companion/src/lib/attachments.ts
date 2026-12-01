import { FilePicker, type PickedFile } from '@capawesome/capacitor-file-picker';
import { Capacitor } from '@capacitor/core';
import { blobAsDataUrl } from './image-file';
import type { GatewayAttachment, TranscriptAttachment } from './types';
import { randomUuid } from './uuid';

export interface PendingAttachment extends GatewayAttachment {
  id: string;
  size: number;
  previewUrl: string;
}

export interface PickAttachmentResult {
  attachments: PendingAttachment[];
  rejected: string[];
}

/**
 * The composer's notice for everything a pick REFUSED: ONE LINE PER FILE.
 *
 * A refusal names a file and says why, so five refused files are five facts.
 * Joined into one sentence they stop being readable — nobody can tell which
 * name belongs to which reason, which is exactly what dropping a folder of
 * spreadsheets produces. A leading dash makes the list a list.
 */
export function rejectionNotice(rejected: readonly string[]): string | null {
  if (!rejected.length) return null;
  return rejected.map((reason) => `- ${reason}`).join('\n');
}

const DEFAULT_IMAGE_MEDIA_TYPES = [
  'image/jpeg',
  'image/png',
  'image/gif',
  'image/webp',
  'image/bmp',
  'image/heic',
  'image/heif',
  'image/avif',
];

// A clip attaches everywhere a picture does. The engine is what makes that
// honest: `image-convert/video->wire-gif` samples the video into an animated
// GIF for the provider, so the model sees MOTION rather than a filename, while
// the session DB keeps the original bytes for replay. The app therefore only
// has to admit the type, size it, and play it back.
const DEFAULT_VIDEO_MEDIA_TYPES = ['video/mp4', 'video/quicktime'];

// A recording attaches the same way, and the engine is honest about it in the
// other direction: no multimodal wire has a block for audio, so the gateway
// stores the bytes for the HUMAN and NAMES the file to the model. The app owes
// it the same three things — admit the type, size it, play it back.
const DEFAULT_AUDIO_MEDIA_TYPES = [
  'audio/mpeg',
  'audio/aac',
  'audio/mp4',
  'audio/wav',
  'audio/aiff',
  'audio/x-caf',
  'audio/amr',
  'audio/ogg',
  'audio/flac',
];

// A document is stored for the human and named to the model. The Files door must
// advertise these even though the gallery door has nothing to do with them.
const DEFAULT_DOCUMENT_MEDIA_TYPES = [
  'application/pdf',
  'application/xhtml+xml',
  'text/html',
  'text/markdown',
  'text/x-markdown',
  'text/csv',
  'text/tab-separated-values',
  'application/vnd.openxmlformats-officedocument.wordprocessingml.document',
  'application/zip',
];

const DEFAULT_MEDIA_TYPES = [
  ...DEFAULT_IMAGE_MEDIA_TYPES,
  ...DEFAULT_DOCUMENT_MEDIA_TYPES,
  ...DEFAULT_VIDEO_MEDIA_TYPES,
  ...DEFAULT_AUDIO_MEDIA_TYPES,
  'application/gzip',
  'application/x-gzip',
  'application/x-ndjson',
];

// Intake ceiling, not the provider's: the gateway shrinks an oversize still on
// the way out, so a phone photo is worth uploading. `max_file_bytes` from the
// handshake wins; this only backstops an older gateway.
const DEFAULT_MAX_FILE_BYTES = 25 * 1024 * 1024;
// A clip is megabytes where a screenshot is kilobytes; the gateway advertises
// its own ceiling (`max_video_bytes`) and this only backstops an older one.
const DEFAULT_MAX_VIDEO_BYTES = 32 * 1024 * 1024;
// A recording has its own ceiling, above the clip's: an hour of speech is tens of
// megabytes, and it never ships verbatim. `max_audio_bytes` from the handshake wins.
const DEFAULT_MAX_AUDIO_BYTES = 64 * 1024 * 1024;

/** Playable-not-still: the ONE test both the size limit and the preview key off. */
export function isVideoMediaType(media: string | null | undefined): boolean {
  return !!media && media.startsWith('video/');
}

/** Audible-not-visible: a recording has no thumbnail, only a player. */
export function isAudioMediaType(media: string | null | undefined): boolean {
  return !!media && media.startsWith('audio/');
}

export interface AttachmentLimits {
  maxFiles?: number;
  maxFileBytes?: number;
  maxVideoBytes?: number;
  maxAudioBytes?: number;
  mediaTypes?: string[];
}

/** Whether a transcript row carries the bytes of its attachment. */
export function hasAttachmentBytes(attachment: TranscriptAttachment): attachment is GatewayAttachment {
  return !!attachment.base64;
}

/**
 * The gateway's copy of a sent attachment, back in the composer. Some rows hold
 * the whole data URL and some only its payload; the composer needs the data URL.
 */
export function pendingFromGateway(attachment: GatewayAttachment): PendingAttachment {
  const base64 = attachment.base64.startsWith('data:')
    ? attachment.base64
    : `data:${attachment.media_type};base64,${attachment.base64}`;
  const payload = base64.slice(base64.indexOf(',') + 1);
  const padding = payload.endsWith('==') ? 2 : payload.endsWith('=') ? 1 : 0;
  return {
    id: randomUuid(),
    filename: attachment.filename,
    media_type: attachment.media_type,
    base64,
    previewUrl: base64,
    size: attachment.size ?? Math.floor((payload.length * 3) / 4) - padding,
    ...(attachment.reference ? { reference: attachment.reference } : {}),
  };
}

function base64AsBlob(base64: string, mimeType: string): Blob {
  const payload = base64.startsWith('data:') ? base64.slice(base64.indexOf(',') + 1) : base64;
  const binary = atob(payload);
  const bytes = new Uint8Array(binary.length);
  for (let i = 0; i < binary.length; i += 1) bytes[i] = binary.charCodeAt(i);
  return new Blob([bytes], { type: mimeType });
}

// A blob whose `type` is the media type WE resolved. It routinely is not the
// platform's: Android hands a voice memo over as `application/octet-stream`, and
// the data URL built from such a blob will not play in an <audio> element even
// though the bytes are a perfect recording.
function retyped(blob: Blob, mediaType: string): Blob {
  return blob.type === mediaType ? blob : new Blob([blob], { type: mediaType });
}

// The picker hands back whichever of data/blob/path the platform had; the rest
// of this module only ever wants a Blob, because that is what decodes.
async function pickedFileBlob(file: PickedFile, mediaType: string): Promise<Blob> {
  if (file.blob) return retyped(file.blob, mediaType);
  if (file.data) return base64AsBlob(file.data, mediaType);
  if (file.path) {
    const readablePath = Capacitor.convertFileSrc(file.path);
    const response = await fetch(readablePath);
    if (!response.ok) throw new Error(`Could not read ${file.name}`);
    return retyped(await response.blob(), mediaType);
  }
  throw new Error(`Could not read ${file.name}`);
}

// ONE candidate, however it was chosen: picker entry, pasted clipboard item or
// dropped File. Bytes stay behind a thunk so a rejected candidate is never read.
interface MediaCandidate {
  name: string;
  mimeType: string;
  blob: () => Promise<Blob>;
}

interface PreparedAttachment {
  filename: string;
  mediaType: string;
  dataUrl: string;
  size: number;
}

/**
 * Blob -> the exact envelope the gateway is given.
 *
 * NO OPTIMIZATION, here or anywhere: vis sends, stores and replays exactly the
 * bytes the user picked. A payload the gateway would refuse in one request is
 * REJECTED with a reason the user can act on, rather than silently resampled
 * behind their back — image optimization is a real problem with real tradeoffs
 * and vis does not pretend to solve it by shrinking things in the dark. The
 * same holds for a clip: transcoding for the provider is the ENGINE's job, on
 * a copy, and never costs the user the original.
 */
async function prepareAttachment(
  blob: Blob,
  name: string,
  mimeType: string,
  maxBytes: number,
): Promise<PreparedAttachment> {
  if (blob.size > maxBytes) {
    throw new Error(`larger than ${Math.round(maxBytes / 1024 / 1024)} MB`);
  }
  return {
    filename: name,
    mediaType: mimeType,
    dataUrl: await blobAsDataUrl(blob),
    size: blob.size,
  };
}

// The single admission gate: what the gateway accepts, and how many bytes of it.
// A clip and a still have different ceilings, so the limit is per candidate.
function attachmentGate({
  maxFileBytes = DEFAULT_MAX_FILE_BYTES,
  maxVideoBytes = DEFAULT_MAX_VIDEO_BYTES,
  maxAudioBytes = DEFAULT_MAX_AUDIO_BYTES,
  mediaTypes = DEFAULT_MEDIA_TYPES,
}: AttachmentLimits) {
  return {
    accepts: (mimeType: string) => mediaTypes.includes(mimeType),
    limitFor: (mimeType: string) => {
      if (isAudioMediaType(mimeType)) return maxAudioBytes;
      if (isVideoMediaType(mimeType)) return maxVideoBytes;
      return maxFileBytes;
    },
  };
}

// WHY a candidate was refused, in the reader's words. "Unsupported media
// format" names neither the file's type nor anything to do about it, and a
// notice that repeats it once per file is a wall of the same dead end.
function unsupportedReason(mimeType: string): string {
  return mimeType
    ? `${mimeType} is not an accepted attachment format`
    : 'its file type could not be recognised';
}

async function collectAttachments(
  candidates: MediaCandidate[],
  limits: AttachmentLimits,
): Promise<PickAttachmentResult> {
  const { maxFiles = 8 } = limits;
  const gate = attachmentGate(limits);
  const rejected: string[] = [];
  const accepted = candidates.filter((candidate) => {
    if (gate.accepts(candidate.mimeType)) return true;
    rejected.push(`${candidate.name}: ${unsupportedReason(candidate.mimeType)}`);
    return false;
  });
  // Native path reads and data-URL encodes are independent. Starting all of them
  // together avoids paying one complete file-copy latency per attachment.
  const prepared = await Promise.all(
    accepted.map(async (candidate) => {
      try {
        return {
          candidate,
          value: await prepareAttachment(
            await candidate.blob(),
            candidate.name,
            candidate.mimeType,
            gate.limitFor(candidate.mimeType),
          ),
        };
      } catch (cause) {
        return { candidate, error: (cause as Error).message };
      }
    }),
  );
  const attachments: PendingAttachment[] = [];
  for (const result of prepared) {
    const { candidate } = result;
    if ('error' in result) {
      rejected.push(`${candidate.name}: ${result.error}`);
      continue;
    }
    if (attachments.length >= maxFiles) {
      rejected.push(`${candidate.name}: limit of ${maxFiles} attachments reached`);
      continue;
    }
    attachments.push({
      id: randomUuid(),
      filename: result.value.filename,
      media_type: result.value.mediaType,
      base64: result.value.dataUrl,
      previewUrl: result.value.dataUrl,
      size: result.value.size,
    });
  }
  return { attachments, rejected };
}

// The document browser is the one picker that hands back a file the platform
// could not name: an iCloud Drive item and a voice memo routinely arrive with an
// empty `mimeType`. The extension is then the only claim there is — and it stays
// a claim: the gateway validates the bytes (including UTF-8 for Markdown),
// so a filename alone cannot make binary data a document.
const EXTENSION_MEDIA_TYPES: Record<string, string> = {
  jpg: 'image/jpeg',
  jpeg: 'image/jpeg',
  png: 'image/png',
  gif: 'image/gif',
  webp: 'image/webp',
  bmp: 'image/bmp',
  heic: 'image/heic',
  heif: 'image/heif',
  hif: 'image/heif',
  avif: 'image/avif',
  pdf: 'application/pdf',
  html: 'text/html',
  htm: 'text/html',
  xhtml: 'application/xhtml+xml',
  md: 'text/markdown',
  markdown: 'text/markdown',
  mdown: 'text/markdown',
  mkd: 'text/markdown',
  csv: 'text/csv',
  tsv: 'text/tab-separated-values',
  docx: 'application/vnd.openxmlformats-officedocument.wordprocessingml.document',
  gz: 'application/gzip',
  zip: 'application/zip',
  jsonl: 'application/x-ndjson',
  ndjson: 'application/x-ndjson',
  mp4: 'video/mp4',
  m4v: 'video/mp4',
  mov: 'video/quicktime',
  mp3: 'audio/mpeg',
  m4a: 'audio/mp4',
  wav: 'audio/wav',
  ogg: 'audio/ogg',
  oga: 'audio/ogg',
  flac: 'audio/flac',
  aac: 'audio/aac',
  m4b: 'audio/mp4',
  aif: 'audio/aiff',
  aiff: 'audio/aiff',
  aifc: 'audio/aiff',
  caf: 'audio/x-caf',
  amr: 'audio/amr',
  opus: 'audio/ogg',
};

// A claim of "some bytes" is no claim at all. Android's document provider
// answers `application/octet-stream` for anything its MIME table does not know —
// a voice memo, a recording synced from a desktop — and believing that word
// costs the user the file, since the gate then refuses a format the gateway
// takes. The extension is the better guess, and the gateway's byte validation
// is the verdict either way.
const UNNAMED_MEDIA_TYPES = ['application/octet-stream', 'binary/octet-stream'];

// A TEXT format is the one thing a FILENAME settles better than the platform
// does. The `.csv` a colleague shared arrives as `text/plain` from one browser,
// `application/vnd.ms-excel` from a machine with Excel installed and
// `application/csv` from a download server; none of those words says "table",
// and the gate would refuse two of them outright. The extension decides for
// these, and the gateway's own UTF-8 check is still the verdict on the bytes.
const TEXT_EXTENSION_MEDIA_TYPES = ['text/markdown', 'text/csv', 'text/tab-separated-values'];
const LOOSE_TEXT_MEDIA_TYPES = [
  'text/plain',
  'application/vnd.ms-excel',
  'application/csv',
  'text/x-csv',
  'application/x-csv',
  'text/comma-separated-values',
  'text/tsv',
  'text/x-tsv',
];

// One format, MANY spellings: a download server answers `application/csv`, an
// Excel export says `text/x-csv`, a Markdown provider says `text/x-markdown`, and
// macOS names a voice memo `audio/x-m4a`. The gateway stores one canonical name
// for each, so a file that names itself with a variant is admitted under the
// name the gate and the shelf both know.
const CANONICAL_MEDIA_TYPES: Record<string, string> = {
  'text/x-markdown': 'text/markdown',
  'application/csv': 'text/csv',
  'text/x-csv': 'text/csv',
  'application/x-csv': 'text/csv',
  'text/comma-separated-values': 'text/csv',
  'text/tsv': 'text/tab-separated-values',
  'text/x-tsv': 'text/tab-separated-values',
  'audio/x-m4a': 'audio/mp4',
  'audio/m4a': 'audio/mp4',
  'audio/x-wav': 'audio/wav',
  'audio/wave': 'audio/wav',
  'audio/vnd.wave': 'audio/wav',
  'audio/mp3': 'audio/mpeg',
  'audio/x-aiff': 'audio/aiff',
  'audio/x-flac': 'audio/flac',
  'application/x-zip-compressed': 'application/zip',
  'application/x-zip': 'application/zip',
  'audio/x-aac': 'audio/aac',
};

/** What a picked file CLAIMS to be: the platform's word, else its extension. */
export function candidateMediaType(name: string, declared: string | null | undefined): string {
  const claim = (declared ?? '').split(';')[0].trim().toLowerCase();
  const extension = (name.split('.').pop() ?? '').toLowerCase();
  const inferred = EXTENSION_MEDIA_TYPES[extension];
  if (
    inferred &&
    TEXT_EXTENSION_MEDIA_TYPES.includes(inferred) &&
    (!claim || LOOSE_TEXT_MEDIA_TYPES.includes(claim) || UNNAMED_MEDIA_TYPES.includes(claim))
  ) {
    return inferred;
  }
  const canonical = CANONICAL_MEDIA_TYPES[claim];
  if (canonical) return canonical;
  if (claim && !UNNAMED_MEDIA_TYPES.includes(claim)) return claim;
  return inferred ?? claim;
}

/** Picker entries as candidates — the one shape every chooser funnels into. */
function pickedCandidates(files: PickedFile[]): MediaCandidate[] {
  return files.map((file) => {
    const mimeType = candidateMediaType(file.name, file.mimeType);
    return {
      name: file.name,
      mimeType,
      blob: () => pickedFileBlob(file, mimeType),
    };
  });
}

export async function pickMediaAttachments(
  limits: AttachmentLimits = {},
): Promise<PickAttachmentResult> {
  const mediaTypes = limits.mediaTypes ?? DEFAULT_MEDIA_TYPES;
  // Native gets the OS gallery sheet: `pickMedia` when the gateway takes clips,
  // `pickImages` when it does not, so a video the server would refuse is never
  // even offered. Web falls back to the typed file dialog.
  const wantsVideo = mediaTypes.some(isVideoMediaType);
  const result = Capacitor.isNativePlatform()
    ? await (wantsVideo ? FilePicker.pickMedia : FilePicker.pickImages)({
        readData: false,
        skipTranscoding: false,
        ordered: true,
      })
    : await FilePicker.pickFiles({ types: mediaTypes, readData: false });

  return collectAttachments(pickedCandidates(result.files), limits);
}

/**
 * The FILES door: the platform's own document browser, not its photo gallery.
 *
 * The gallery sheet can only offer what the camera roll holds. A voice memo, a
 * clip that arrived in a chat, a recording synced from a desktop and a picture
 * that was saved to Files instead of Photos all live somewhere the gallery
 * cannot see — so on a phone the `+` could reach none of them, however many
 * media types the gateway advertised. `pickFiles` is the same call the web
 * dialog already makes, and the same gate then judges the candidate: one
 * chooser more, no second idea of what is acceptable.
 */
export async function pickDocumentAttachments(
  limits: AttachmentLimits = {},
): Promise<PickAttachmentResult> {
  const types = limits.mediaTypes ?? DEFAULT_MEDIA_TYPES;
  const result = await FilePicker.pickFiles({ types, readData: false });
  return collectAttachments(pickedCandidates(result.files), limits);
}

/** Capture one new photo with the native camera, then apply the normal attachment gate. */
export async function capturePhotoAttachment(
  limits: AttachmentLimits = {},
): Promise<PickAttachmentResult> {
  const { Camera, CameraResultType, CameraSource } = await import('@capacitor/camera');
  const permission = await Camera.requestPermissions({
    permissions: ['camera'],
  });
  if (permission.camera === 'denied') {
    throw new Error('Camera access was denied — enable it in Settings');
  }

  const photo = await Camera.getPhoto({
    quality: 100,
    allowEditing: false,
    correctOrientation: true,
    resultType: CameraResultType.Uri,
    saveToGallery: false,
    source: CameraSource.Camera,
  });
  if (!photo.webPath) throw new Error('The camera did not return a photo');

  const format = photo.format.toLowerCase();
  const extension = format === 'jpeg' ? 'jpg' : format;
  const mimeType = format === 'jpg' || format === 'jpeg' ? 'image/jpeg' : `image/${format}`;
  const timestamp = new Date().toISOString().replace(/[:.]/gu, '-');
  const response = await fetch(photo.webPath);
  if (!response.ok) throw new Error('Could not read the captured photo');
  const blob = retyped(await response.blob(), mimeType);

  return collectAttachments(
    [
      {
        name: `photo-${timestamp}.${extension}`,
        mimeType,
        blob: async () => blob,
      },
    ],
    { ...limits, maxFiles: 1 },
  );
}

/**
 * Does this drag carry FILES, rather than selected text or a link?
 *
 * The composer claims a drag only when there is something to attach, so
 * dropping a sentence into the box still writes it into the message the way the
 * browser always has.
 */
export function dragCarriesFiles(transfer: DataTransfer | null | undefined): boolean {
  return !!transfer && Array.from(transfer.types).includes('Files');
}

// Build attachments from raw File/Blob objects — the clipboard-paste and
// drag-drop path (web + iOS/Android WKWebView), reusing the same validation
// and data-URL encoding as the native picker above.
export async function attachmentsFromFiles(
  files: File[],
  limits: AttachmentLimits = {},
): Promise<PickAttachmentResult> {
  return collectAttachments(
    files.map((file) => {
      const mimeType = candidateMediaType(file.name, file.type);
      return {
        name:
          file.name ||
          (isVideoMediaType(mimeType)
            ? 'pasted-clip'
            : isAudioMediaType(mimeType)
              ? 'pasted-recording'
              : 'pasted-image'),
        mimeType,
        blob: async () => retyped(file, mimeType),
      };
    }),
    limits,
  );
}

/** A canvas edit is PNG bytes; the name has to follow, or the extension lies. */
function pngFilename(name: string): string {
  const base = name.replace(/\.[^./\\]+$/u, '');
  return `${base || 'image'}.png`;
}

/**
 * Swap one pending attachment's bytes for an edited copy, in its own slot.
 *
 * The id and the position in the composer survive, so annotating a screenshot
 * before sending reads as "the same picture, drawn on" instead of arriving as a
 * second attachment next to the untouched one. Nothing is optimised on the way
 * through — the gateway's ceiling is re-checked here only because burning
 * strokes into a picture can grow the payload, never shrink it.
 */
export async function editedAttachment(
  previous: PendingAttachment,
  edited: Blob,
  limits: AttachmentLimits = {},
): Promise<PendingAttachment> {
  const mediaType = edited.type || 'image/png';
  const gate = attachmentGate(limits);
  if (!gate.accepts(mediaType)) throw new Error(`${mediaType} is not accepted here`);
  const prepared = await prepareAttachment(
    edited,
    pngFilename(previous.filename),
    mediaType,
    gate.limitFor(mediaType),
  );
  return {
    ...previous,
    filename: prepared.filename,
    media_type: prepared.mediaType,
    base64: prepared.dataUrl,
    previewUrl: prepared.dataUrl,
    size: prepared.size,
  };
}
