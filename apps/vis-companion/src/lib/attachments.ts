import { FilePicker, type PickedFile } from '@capawesome/capacitor-file-picker';
import { EXTENSION_MEDIA_TYPES } from './file-types';
import { Capacitor } from '@capacitor/core';
import { blobAsDataUrl } from './image-file';
import type { GatewayAttachment, HeldAttachment } from './types';
import type { Capabilities } from './wire.generated';
import { randomUuid } from './uuid';

export interface PendingAttachment extends GatewayAttachment {
  id: string;
  size: number;
  previewUrl: string;
}

const MEMBER_ATTACHMENT_MAX_FILES = 8;
const MEMBER_ATTACHMENT_MAX_BYTES = 25 * 1024 * 1024;

/** A Personal message has a total limit in addition to the advertised per-file limits. */
export function memberAttachmentRefusal(files: readonly Pick<PendingAttachment, 'size'>[]): string | null {
  if (files.length > MEMBER_ATTACHMENT_MAX_FILES) return `You can attach up to ${MEMBER_ATTACHMENT_MAX_FILES} files.`;
  if (files.reduce((total, file) => total + file.size, 0) > MEMBER_ATTACHMENT_MAX_BYTES) {
    return 'Attachments can total up to 25 MiB per message.';
  }
  return null;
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

/** Playable-not-still: the ONE test both the size limit and the preview key off. */
export function isVideoMediaType(media: string | null | undefined): boolean {
  return !!media && media.startsWith('video/');
}

/** Audible-not-visible: a recording has no thumbnail, only a player. */
export function isAudioMediaType(media: string | null | undefined): boolean {
  return !!media && media.startsWith('audio/');
}

export interface AttachmentLimits {
  maxFiles: number;
  maxFileBytes: number;
  maxVideoBytes?: number;
  maxAudioBytes?: number;
  mediaTypes: string[];
}

export const ATTACHMENTS_UNAVAILABLE = 'Attachment capabilities are unavailable from the gateway.';

type AttachmentCapability = Capabilities['features']['attachments'];
type LegacyLimits = 'max_video_bytes' | 'max_audio_bytes';
type AttachmentFeature = Omit<AttachmentCapability, 'transport' | LegacyLimits> &
  Partial<Pick<AttachmentCapability, LegacyLimits>>;

function advertisedLimit(value: number | undefined): number | undefined {
  return value !== undefined && Number.isSafeInteger(value) && value > 0 ? value : undefined;
}

/** A missing media limit disables only that media class. */
export function attachmentLimits(feature?: AttachmentFeature): AttachmentLimits | null {
  if (!feature?.enabled) return null;
  const maxFiles = advertisedLimit(feature.max_files);
  const maxFileBytes = advertisedLimit(feature.max_file_bytes);
  if (maxFiles === undefined || maxFileBytes === undefined || !feature.media_types?.length) return null;
  return {
    maxFiles,
    maxFileBytes,
    maxVideoBytes: advertisedLimit(feature.max_video_bytes),
    maxAudioBytes: advertisedLimit(feature.max_audio_bytes),
    mediaTypes: feature.media_types,
  };
}

/** Whether a transcript row carries the bytes of its attachment. */
export function hasAttachmentBytes(attachment: HeldAttachment): attachment is GatewayAttachment {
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
    ...(attachment.origin ? { origin: attachment.origin } : {}),
    ...(attachment.native_input !== undefined ? { native_input: attachment.native_input } : {}),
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

function mediaByteLimit(limits: AttachmentLimits, mediaType: string): number | undefined {
  return isAudioMediaType(mediaType) ? limits.maxAudioBytes
    : isVideoMediaType(mediaType) ? limits.maxVideoBytes : limits.maxFileBytes;
}

async function attachmentBytes(file: Blob, maxBytes: number) {
  if (file.size > maxBytes) throw new Error(`larger than ${Math.round(maxBytes / 1024 / 1024)} MB`);
  const base64 = await blobAsDataUrl(file);
  return { base64, previewUrl: base64, size: file.size };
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
  const { maxFiles, mediaTypes } = limits;
  const acceptedTypes = new Set(mediaTypes);
  const rejected: string[] = [];
  const accepted = candidates.filter(({ name, mimeType }) => {
    if (acceptedTypes.has(mimeType)) return true;
    rejected.push(`${name}: ${unsupportedReason(mimeType)}`);
    return false;
  });
  const attachments: PendingAttachment[] = [];
  let offset = 0;
  // Read in parallel, but never start more files than can still fit.
  while (offset < accepted.length && attachments.length < maxFiles) {
    const batch = accepted.slice(offset, offset + maxFiles - attachments.length);
    offset += batch.length;
    const results = await Promise.all(batch.map(async ({ name, mimeType, blob }) => {
      try {
        const maxBytes = mediaByteLimit(limits, mimeType);
        if (maxBytes === undefined) throw new Error('the gateway did not advertise a size limit for this format');
        const bytes = await attachmentBytes(await blob(), maxBytes);
        return { id: randomUuid(), filename: name, media_type: mimeType, ...bytes };
      } catch (cause) {
        return `${name}: ${(cause as Error).message}`;
      }
    }));
    for (const result of results) {
      if (typeof result === 'string') rejected.push(result);
      else attachments.push(result);
    }
  }
  for (const { name } of accepted.slice(offset)) rejected.push(`${name}: limit of ${maxFiles} attachments reached`);
  return { attachments, rejected };
}

// The document browser is the one picker that hands back a file the platform
// could not name: an iCloud Drive item and a voice memo routinely arrive with an
// empty `mimeType`. The extension is then the only claim there is — and it stays
// a claim: the gateway validates the bytes (including UTF-8 for Markdown),
// so a filename alone cannot make binary data a document.
// `contract/schema/media.json` owns EXTENSION_MEDIA_TYPES; the gateway types files by the same table.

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
  const inferred = Object.hasOwn(EXTENSION_MEDIA_TYPES, extension) ? EXTENSION_MEDIA_TYPES[extension] : undefined;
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
  limits: AttachmentLimits,
): Promise<PickAttachmentResult> {
  const mediaTypes = limits.mediaTypes;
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
  limits: AttachmentLimits,
): Promise<PickAttachmentResult> {
  const types = limits.mediaTypes;
  const result = await FilePicker.pickFiles({ types, readData: false });
  return collectAttachments(pickedCandidates(result.files), limits);
}

/** Capture one new photo with the native camera, then apply the normal attachment gate. */
export async function capturePhotoAttachment(
  limits: AttachmentLimits,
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
  limits: AttachmentLimits,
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
  limits: AttachmentLimits,
): Promise<PendingAttachment> {
  const mediaType = edited.type || 'image/png';
  if (!limits.mediaTypes.includes(mediaType)) throw new Error(`${mediaType} is not accepted here`);
  const maxBytes = mediaByteLimit(limits, mediaType);
  if (maxBytes === undefined) throw new Error('The gateway did not advertise a size limit for this format');
  return {
    ...previous,
    filename: pngFilename(previous.filename),
    media_type: mediaType,
    ...await attachmentBytes(edited, maxBytes),
  };
}

/** Who shared this copy and which version it is. The sender supplies it, so it proves nothing. */
export function originLabel(file: Pick<GatewayAttachment, 'origin'>): string {
  return file.origin ? `From ${file.origin.author} · version ${file.origin.version}` : '';
}
