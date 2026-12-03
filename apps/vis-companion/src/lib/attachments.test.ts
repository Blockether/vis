/**
 * The composer's `+` and what it is allowed to hand the gateway.
 *
 * Two things it could not do before: reach a file the photo gallery cannot see
 * (a voice memo, a document, a clip that arrived in a chat — none of them are in
 * the camera roll), and admit a recording at all. The gate is shared by every
 * chooser, so these pin the gate and the door in one place.
 *
 * @vitest-environment jsdom
 */
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import gatewaySchema from '../../../../packages/vis-contract/resources/vis-contract/schema/gateway.json';

const filePicker = vi.hoisted(() => ({
  pickFiles: vi.fn(),
  pickMedia: vi.fn(),
  pickImages: vi.fn(),
}));

vi.mock('@capawesome/capacitor-file-picker', () => ({ FilePicker: filePicker }));
vi.mock('@capacitor/core', () => ({
  Capacitor: { isNativePlatform: () => true, convertFileSrc: (path: string) => `native:${path}` },
}));

import {
  attachmentLimits,
  attachmentsFromFiles as collectFiles,
  candidateMediaType,
  dragCarriesFiles,
  pendingFromGateway,
  pickDocumentAttachments as pickDocuments,
  rejectionNotice,
  type AttachmentLimits,
} from './attachments';
import { attachmentFeature, testAttachmentLimits } from './attachment-fixtures';

function attachmentsFromFiles(files: File[], overrides?: Partial<AttachmentLimits>) {
  return collectFiles(files, testAttachmentLimits(overrides));
}

function pickDocumentAttachments(overrides?: Partial<AttachmentLimits>) {
  return pickDocuments(testAttachmentLimits(overrides));
}

it('uses a gateway fixture with all required attachment capability fields', () => {
  expect(Object.keys(attachmentFeature)).toEqual(expect.arrayContaining(
    gatewaySchema.$defs.attachment_capabilities.required,
  ));
});

it('takes every intake limit from the gateway and refuses absent or disabled features', () => {
  const feature = { ...attachmentFeature, max_files: 2, max_file_bytes: 90, max_video_bytes: 100, max_audio_bytes: 110, media_types: ['image/png'] };
  expect(attachmentLimits(feature)).toEqual({ maxFiles: 2, maxFileBytes: 90, maxVideoBytes: 100, maxAudioBytes: 110, mediaTypes: ['image/png'] });
  expect(attachmentLimits()).toBeNull();
  expect(attachmentLimits({ ...feature, enabled: false })).toBeNull();
  expect(attachmentLimits({ ...feature, max_file_bytes: 0 })).toBeNull();
});


it('accepts stills without audio and video limits and does not read recordings', async () => {
  const { max_audio_bytes: _audio, max_video_bytes: _video, ...olderGateway } = attachmentFeature;
  const limits = attachmentLimits(olderGateway);
  expect(limits).not.toBeNull();
  if (!limits) throw new Error('Missing still attachment limits');
  const result = await collectFiles([
    new File(['pixels'], 'still.png', { type: 'image/png' }),
    new File(['audio'], 'voice.wav', { type: 'audio/wav' }),
    new File(['video'], 'clip.mp4', { type: 'video/mp4' }),
  ], limits);
  expect(result.attachments.map(({ filename }) => filename)).toEqual(['still.png']);
  expect(result.rejected).toEqual([
    'voice.wav: the gateway did not advertise a size limit for this format',
    'clip.mp4: the gateway did not advertise a size limit for this format',
  ]);
});

it('reads only enough native files to fill the gateway slots, even after a failed read', async () => {
  const fetchFile = vi.fn(async (path: string) => path === 'native:/bad.png'
    ? new Response(null, { status: 404 }) : new Response('pixels'));
  vi.stubGlobal('fetch', fetchFile);
  try {
    filePicker.pickFiles.mockResolvedValue({ files: ['bad', 'good', 'extra'].map((name) => ({
      name: `${name}.png`, mimeType: 'image/png', path: `/${name}.png`,
    })) });
    const result = await pickDocumentAttachments({ maxFiles: 1 });
    expect(result.attachments.map(({ filename }) => filename)).toEqual(['good.png']);
    expect(result.rejected).toEqual(['bad.png: Could not read bad.png', 'extra.png: limit of 1 attachments reached']);
    expect(fetchFile.mock.calls.flat()).toEqual(['native:/bad.png', 'native:/good.png']);
  } finally {
    vi.unstubAllGlobals();
  }
});

/** One picked file, exactly as the plugin hands it over. */
function picked(name: string, mimeType: string, bytes = 64) {
  return {
    name,
    mimeType,
    blob: new Blob([new Uint8Array(bytes)], { type: mimeType }),
  };
}

beforeEach(() => {
  filePicker.pickFiles.mockReset();
  filePicker.pickMedia.mockReset();
  filePicker.pickImages.mockReset();
});

afterEach(() => vi.unstubAllGlobals());

// Regression #299: selecting files must also work without the secure-context UUID API.
describe('attachments over non-secure HTTP', () => {
  it('assigns distinct UUIDs when randomUUID is unavailable', async () => {
    vi.stubGlobal('crypto', {
      getRandomValues: globalThis.crypto.getRandomValues.bind(globalThis.crypto),
    });
    const result = await attachmentsFromFiles([
      new File(['# First\n'], 'first.md', { type: 'text/markdown' }),
      new File(['# Second\n'], 'second.md', { type: 'text/markdown' }),
    ]);

    expect(result.rejected).toEqual([]);
    expect(result.attachments).toHaveLength(2);
    for (const attachment of result.attachments) {
      expect(attachment.id).toMatch(
        /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/,
      );
    }
    expect(result.attachments[0].id).not.toBe(result.attachments[1].id);
  });
});

describe('the FILES door', () => {
  it('opens the document browser, not the gallery sheet', async () => {
    filePicker.pickFiles.mockResolvedValue({
      files: [picked('memo.m4a', 'audio/mp4')],
    });

    const result = await pickDocumentAttachments({
      mediaTypes: ['image/png', 'audio/mp4'],
    });

    expect(filePicker.pickMedia).not.toHaveBeenCalled();
    expect(filePicker.pickImages).not.toHaveBeenCalled();
    expect(filePicker.pickFiles).toHaveBeenCalledWith({
      types: ['image/png', 'audio/mp4'],
      readData: false,
    });
    expect(result.rejected).toEqual([]);
    expect(result.attachments.map((a) => a.media_type)).toEqual(['audio/mp4']);
    expect(result.attachments[0].filename).toBe('memo.m4a');
  });

  it('reads several native files concurrently instead of serializing their copies', async () => {
    filePicker.pickFiles.mockResolvedValue({
      files: [
        { name: 'one.png', mimeType: 'image/png', path: '/one.png' },
        { name: 'two.png', mimeType: 'image/png', path: '/two.png' },
      ],
    });
    const releases: Array<() => void> = [];
    const fetchMock = vi.fn(
      () =>
        new Promise<Response>((resolve) =>
          releases.push(() =>
            resolve({
              ok: true,
              blob: async () => new Blob([new Uint8Array(8)], { type: 'image/png' }),
            } as Response),
          ),
        ),
    );
    vi.stubGlobal('fetch', fetchMock);

    const pending = pickDocumentAttachments({ mediaTypes: ['image/png'] });
    await Promise.resolve();
    await Promise.resolve();

    expect(fetchMock).toHaveBeenCalledTimes(2);
    expect(fetchMock).toHaveBeenNthCalledWith(1, 'native:/one.png');
    expect(fetchMock).toHaveBeenNthCalledWith(2, 'native:/two.png');
    releases.forEach((release) => release());
    await expect(pending).resolves.toMatchObject({ rejected: [], attachments: [{}, {}] });
  });

  it('claims a file the platform could not name by its extension', async () => {
    filePicker.pickFiles.mockResolvedValue({
      files: [picked('interview.mp3', '')],
    });

    const result = await pickDocumentAttachments({
      mediaTypes: ['audio/mpeg'],
    });

    expect(result.rejected).toEqual([]);
    expect(result.attachments.map((a) => a.media_type)).toEqual(['audio/mpeg']);
  });

  it('takes iPhone, generic, camera and AVIF HEIF photos, with or without a platform type', async () => {
    filePicker.pickFiles.mockResolvedValue({
      files: [
        picked('IMG_0001.HEIC', ''),
        picked('IMG_0002.heif', 'image/heif'),
        picked('DSC_0003.HIF', ''),
        picked('render.avif', ''),
      ],
    });

    const result = await pickDocumentAttachments();

    expect(result.rejected).toEqual([]);
    expect(result.attachments.map((a) => a.media_type)).toEqual([
      'image/heic',
      'image/heif',
      'image/heif',
      'image/avif',
    ]);
  });

  it.each([
    ['bundle.zip', ''],
    ['bundle.zip', 'application/octet-stream'],
    ['windows.zip', 'application/x-zip-compressed'],
    ['legacy.zip', 'application/x-zip'],
  ])('admits the ZIP archive %s (%s) as application/zip', async (name, media) => {
    filePicker.pickFiles.mockResolvedValue({ files: [picked(name, media)] });

    const result = await pickDocumentAttachments({ mediaTypes: ['application/zip'] });

    expect(result.rejected).toEqual([]);
    expect(result.attachments[0].media_type).toBe('application/zip');
  });
  it('refuses what this gateway never said it takes', async () => {
    filePicker.pickFiles.mockResolvedValue({
      files: [picked('archive.zip', 'application/zip')],
    });

    const result = await pickDocumentAttachments({ mediaTypes: ['audio/mp4'] });

    expect(result.attachments).toEqual([]);
    expect(result.rejected).toEqual([
      'archive.zip: application/zip is not an accepted attachment format',
    ]);
  });
});

describe('what a recording is measured against', () => {
  it('is the recording ceiling, never the still one', async () => {
    const files = [new File([new Uint8Array(512)], 'memo.m4a', { type: 'audio/mp4' })];

    const accepted = await attachmentsFromFiles(files, {
      mediaTypes: ['audio/mp4'],
      maxFileBytes: 64,
      maxAudioBytes: 4096,
    });
    expect(accepted.rejected).toEqual([]);
    expect(accepted.attachments).toHaveLength(1);

    const refused = await attachmentsFromFiles(files, {
      mediaTypes: ['audio/mp4'],
      maxFileBytes: 4096,
      maxAudioBytes: 64,
    });
    expect(refused.attachments).toEqual([]);
    expect(refused.rejected[0]).toContain('memo.m4a');
  });
});

describe('naming a candidate', () => {

  it('falls back to the extension, and to nothing when that is unknown', () => {
    expect(candidateMediaType('memo.M4A', '')).toBe('audio/mp4');
    expect(candidateMediaType('clip.mov', undefined)).toBe('video/quicktime');
    expect(candidateMediaType('notes', null)).toBe('');
  });
});

// Regression: a desktop drop refused a macOS voice memo typed `audio/x-m4a` and a
// Word document, though the gateway stores both.
describe('what a desktop drop names a memo and a Word document', () => {
  const docx = 'application/vnd.openxmlformats-officedocument.wordprocessingml.document';

  it('admits each under the name the gateway stores', async () => {
    const files = [
      new File([new Uint8Array(16)], 'audio1407418942.m4a', { type: 'audio/x-m4a' }),
      new File([new Uint8Array(16)], 'Tryb.docx', { type: docx }),
    ];

    const result = await attachmentsFromFiles(files, {});

    expect(result.rejected).toEqual([]);
    expect(result.attachments.map((a) => a.media_type)).toEqual(['audio/mp4', docx]);
  });
});

// Regression: an Android voice memo arrives from the document provider with the
// MIME type `application/octet-stream` — `ContentResolver.getType` answers that
// for every URI its table does not know. Believed, that word cost the user the
// file at the gate; carried into the Blob, it also silenced the player, because
// a data URL typed `application/octet-stream` will not decode in an <audio>.
describe('what Android hands over', () => {
  it('names an octet-stream memo by its extension and types its bytes to match', async () => {
    filePicker.pickFiles.mockResolvedValue({
      files: [{ name: 'Recording.m4a', mimeType: 'application/octet-stream', data: 'AAAAAAAA' }],
    });

    const result = await pickDocumentAttachments({ mediaTypes: ['audio/mp4'] });

    expect(result.rejected).toEqual([]);
    expect(result.attachments.map((a) => a.media_type)).toEqual(['audio/mp4']);
    expect(result.attachments[0].previewUrl.startsWith('data:audio/mp4;base64,')).toBe(true);
  });

  it('re-types a dropped file whose Blob the platform left generic', async () => {
    const files = [
      new File([new Uint8Array(64)], 'memo.aac', { type: 'application/octet-stream' }),
    ];

    const result = await attachmentsFromFiles(files, { mediaTypes: ['audio/aac'] });

    expect(result.rejected).toEqual([]);
    expect(result.attachments[0].media_type).toBe('audio/aac');
    expect(result.attachments[0].previewUrl.startsWith('data:audio/aac;base64,')).toBe(true);
  });

  it('keeps an unnameable file unnameable rather than guessing', () => {
    expect(candidateMediaType('memo.m4a', 'application/octet-stream')).toBe('audio/mp4');
    expect(candidateMediaType('blob', 'application/octet-stream')).toBe('application/octet-stream');
  });

  it('takes every recorder format the gateway now advertises', () => {
    expect(candidateMediaType('memo.caf', '')).toBe('audio/x-caf');
    expect(candidateMediaType('memo.amr', '')).toBe('audio/amr');
    expect(candidateMediaType('memo.aiff', '')).toBe('audio/aiff');
    expect(candidateMediaType('memo.aac', '')).toBe('audio/aac');
    expect(candidateMediaType('memo.opus', '')).toBe('audio/ogg');
    expect(candidateMediaType('book.m4b', '')).toBe('audio/mp4');
  });
});

describe('Markdown attachments', () => {
  it.each([
    ['notes.md', ''],
    ['NOTES.MD', 'application/octet-stream'],
    ['notes.markdown', 'text/plain'],
    ['notes.mdown', 'binary/octet-stream'],
    ['notes.mkd', ''],
    ['shared-note', 'text/markdown; charset=utf-8'],
    ['shared-note', 'TEXT/X-MARKDOWN'],
  ])('admits %s declared as %s', async (name, type) => {
    const result = await attachmentsFromFiles([new File(['# Notes\n'], name, { type })]);
    expect(result.rejected).toEqual([]);
    expect(result.attachments[0]).toMatchObject({ filename: name, media_type: 'text/markdown' });
  });

  it('still obeys the gateway format, size and count limits', async () => {
    const file = new File(['# Notes\n'], 'notes.md');
    for (const limits of [{ mediaTypes: ['image/png'] }, { maxFileBytes: 1 }, { maxFiles: 0 }]) {
      const result = await attachmentsFromFiles([file], limits);
      expect(result.attachments).toEqual([]);
      expect(result.rejected).toHaveLength(1);
    }
    expect(candidateMediaType('notes.txt', 'text/plain')).toBe('text/plain');
    expect(candidateMediaType('notes.md', 'image/png')).toBe('image/png');
  });
});

// Regression #261: a colleague's spreadsheets came back as "media not supported".
describe('CSV and TSV attachments', () => {
  it.each([
    ['rows.csv', ''],
    ['ROWS.CSV', 'application/octet-stream'],
    ['rows.csv', 'text/plain'],
    ['rows.csv', 'application/vnd.ms-excel'],
    ['shared-rows', 'text/csv; charset=utf-8'],
    ['shared-rows', 'TEXT/X-CSV'],
  ])('admits %s declared as %s', async (name, type) => {
    const result = await attachmentsFromFiles([new File(['name,total\ncafé,2\n'], name, { type })]);
    expect(result.rejected).toEqual([]);
    expect(result.attachments[0]).toMatchObject({ filename: name, media_type: 'text/csv' });
  });

  it.each([
    ['rows.tsv', ''],
    ['rows.tsv', 'text/plain'],
    ['shared-rows', 'text/tab-separated-values'],
  ])('admits %s declared as %s as a tab-separated table', async (name, type) => {
    const result = await attachmentsFromFiles([new File(['name\ttotal\n'], name, { type })]);
    expect(result.rejected).toEqual([]);
    expect(result.attachments[0]).toMatchObject({
      filename: name,
      media_type: 'text/tab-separated-values',
    });
  });

  it('leaves a type the platform actually named alone', () => {
    expect(candidateMediaType('notes.txt', 'text/plain')).toBe('text/plain');
    expect(candidateMediaType('rows.csv', 'image/png')).toBe('image/png');
  });
});

// Regression #261: every refusal arrived glued into one unreadable sentence.
describe('what the composer says about a refusal', () => {

  it('names the type it refused, or says the type could not be read', async () => {
    const result = await attachmentsFromFiles([
      new File(['MZ'], 'installer.exe', { type: 'application/x-msdownload' }),
      new File([new Uint8Array(4)], 'mystery'),
    ]);
    expect(result.attachments).toEqual([]);
    expect(rejectionNotice(result.rejected)).toBe(
      '- installer.exe: application/x-msdownload is not an accepted attachment format\n' +
        '- mystery: its file type could not be recognised',
    );
  });
});

describe('a drag over the composer', () => {
  it('is claimed only when it carries files', () => {
    const carrying = { types: ['Files', 'text/plain'] } as unknown as DataTransfer;
    const text = { types: ['text/plain'] } as unknown as DataTransfer;
    expect(dragCarriesFiles(carrying)).toBe(true);
    expect(dragCarriesFiles(text)).toBe(false);
    expect(dragCarriesFiles(null)).toBe(false);
  });
});
// Regression: diagnostics shared back to Vis were rejected by paste/file intake.
describe('diagnostics attachments', () => {
  it.each([
    ['vis-diagnostics.jsonl.gz', 'application/gzip'],
    ['vis-diagnostics.jsonl', 'application/x-ndjson'],
  ])('admits %s from the clipboard with an unspecified type', async (name, media) => {
    const result = await attachmentsFromFiles([new File(['log bytes'], name)]);
    expect(result.rejected).toEqual([]);
    expect(result.attachments[0]).toMatchObject({ filename: name, media_type: media });
  });
});

// A queued row pulled back to the composer gets its bytes from the gateway, which
// may store only the payload. The composer chip shows nothing without a data URL.
describe('a gateway attachment back in the composer', () => {
  it('becomes a data URL and keeps its composer marker', () => {
    const pending = pendingFromGateway({
      filename: 'shot.png',
      media_type: 'image/png',
      base64: 'iVBORw0KGgo=',
      reference: '[IMAGE #1]',
    });
    expect(pending).toMatchObject({
      base64: 'data:image/png;base64,iVBORw0KGgo=',
      previewUrl: 'data:image/png;base64,iVBORw0KGgo=',
      reference: '[IMAGE #1]',
      size: 8,
    });
  });
});
