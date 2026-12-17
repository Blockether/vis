import { describe, expect, it } from 'vitest';
import {
  artifactKind,
  artifactMedia,
  artifactTotalLabel,
  attachmentBytes,
  attachmentIsArtifact,
  attachmentIsAudio,
  attachmentIsDoc,
  attachmentIsImage,
  attachmentIsLive,
  attachmentIsPlayable,
  attachmentIsVideo,
  collapseArtifactVersions,
  collapseAttachmentVersions,
  collectArtifacts,
  findArtifactByAttachmentId,
  artifactsFromIndex,
  mergeArtifacts,
  docKindLabel,
  isCodeMedia,
  isDocMedia,
  isMarkdownMedia,
  isTextMedia,
  pageBySize,
  LIVE_ARTIFACT_MEDIA,
  RAIL_PAGE,
  isSubtitleMedia,
} from './artifacts';
import type { SessionArtifact } from './artifacts';
import type { IterationAttachment, TranscriptTurn } from './types';

describe('document media types', () => {
  it.each([
    ['application/pdf', true],
    ['text/html', true],
    ['application/xhtml+xml', true],
    ['TEXT/HTML; charset=utf-8', true],
    ['text/csv', true],
    ['text/tab-separated-values', true],
    ['image/png', false],
    [undefined, false],
  ])('checks whether %s is a document (%s)', (media, expected) => {
    expect(isDocMedia(media)).toBe(expected);
  });
});

// Regression: a `.md` artifact was classified as an unreadable `file`, so the
// artifacts sheet drew it as a `≡` plate on a <div> and tapping the only thing
// the session had produced did nothing.
describe('written artifacts', () => {
  const written = (over: Partial<IterationAttachment>): IterationAttachment =>
    ({ kind: 'file', ...over }) as IterationAttachment;

  it.each([
    ['text/markdown', undefined, true],
    ['text/x-markdown; charset=utf-8', undefined, true],
    ['application/octet-stream', 'notes.md', true],
    ['text/plain', 'README.markdown', true],
    ['text/plain', 'build.log', false],
    ['image/png', 'chart.md', false],
  ])('classifies Markdown for type %s and name %s', (media, name, expected) => {
    expect(isMarkdownMedia(media, name)).toBe(expected);
  });

  it.each([
    ['text/plain', undefined, true],
    ['application/octet-stream', 'run.log', true],
    ['application/pdf', undefined, false],
    ['image/png', undefined, false],
    [undefined, undefined, false],
  ])('classifies plain text for type %s and name %s', (media, name, expected) => {
    expect(isTextMedia(media, name)).toBe(expected);
  });

  it('makes a written note openable instead of a dead tile', () => {
    const note = written({
      media_type: 'text/markdown',
      filename: 'vis-issue-115-comment.md',
    });
    expect(attachmentIsDoc(note)).toBe(true);
    expect(artifactKind(note)).toBe('doc');
    expect(artifactKind(written({ filename: 'notes.md' }))).toBe('doc');
    expect(artifactKind(written({ filename: 'model.bin' }))).toBe('file');
  });

  it.each([
    ['text/markdown', undefined, 'MD'],
    ['application/octet-stream', 'notes.md', 'MD'],
    ['text/plain', 'build.log', 'TXT'],
    ['application/pdf', undefined, 'PDF'],
    ['text/html', undefined, 'HTML'],
  ])('names the document kind for type %s and name %s', (media, name, expected) => {
    expect(docKindLabel(media, name)).toBe(expected);
  });

  it('reads subtitles as a document of their own, not as plain text', () => {
    expect(isSubtitleMedia('text/vtt')).toBe(true);
    expect(isSubtitleMedia('application/octet-stream', 'episode.srt')).toBe(true);
    expect(isSubtitleMedia('text/plain', 'episode.vtt')).toBe(true);
    expect(isSubtitleMedia('text/html', 'episode.vtt')).toBe(false);
    expect(isDocMedia('text/vtt', 'episode.vtt')).toBe(true);
    expect(isTextMedia('text/vtt', 'episode.vtt')).toBe(false);
    expect(attachmentIsDoc({ filename: 'episode.vtt', media_type: 'text/vtt' } as IterationAttachment)).toBe(true);
    expect(docKindLabel('text/vtt', 'episode.vtt')).toBe('VTT');
    expect(docKindLabel('application/x-subrip', 'episode.srt')).toBe('SRT');
  });
});

describe('attachment classification', () => {
  it('reads the media type first and the kind only as a fallback', () => {
    expect(attachmentIsImage({ index: 0, media_type: 'image/png' })).toBe(true);
    expect(attachmentIsImage({ index: 0, kind: 'image' })).toBe(true);
    expect(attachmentIsImage({ index: 0, media_type: 'text/csv' })).toBe(false);
    expect(attachmentIsVideo({ index: 0, media_type: 'video/mp4' })).toBe(true);
    expect(attachmentIsAudio({ index: 0, media_type: 'audio/mp4' })).toBe(true);
    expect(attachmentIsAudio({ index: 0, media_type: 'video/mp4' })).toBe(false);
    expect(attachmentIsDoc({ index: 0, media_type: 'application/pdf' })).toBe(true);
    expect(attachmentIsDoc({ index: 0, kind: 'doc' })).toBe(true);
  });

  it('infers clips only when the media type is missing or generic', () => {
    expect(attachmentIsVideo({ index: 0, filename: 'clip.mov' })).toBe(true);
    expect(attachmentIsVideo({ index: 0, filename: 'clip.m4v', media_type: 'binary/octet-stream' })).toBe(true);
    expect(attachmentIsVideo({ index: 0, filename: 'memo.mp4', media_type: 'audio/mp4' })).toBe(false);
    expect(attachmentIsVideo({ index: 0, filename: 'mp4' })).toBe(false);
  });

  it('puts a still, a clip and a recording on the same rail and nothing else', () => {
    expect(attachmentIsPlayable({ index: 0, media_type: 'image/png' })).toBe(true);
    expect(attachmentIsPlayable({ index: 0, media_type: 'video/mp4' })).toBe(true);
    expect(attachmentIsPlayable({ index: 0, media_type: 'audio/mpeg' })).toBe(true);
    expect(attachmentIsPlayable({ index: 0, media_type: 'application/pdf' })).toBe(false);
  });

  const run = {
    index: 0,
    kind: 'file',
    media_type: LIVE_ARTIFACT_MEDIA,
    filename: 'fleet-scan.live.ndjson',
  };

  // A settled live view is filed as a FILE carrying the engine's own media type
  // (`hi-spec/live-artifact-media-type`), so the media type — never the `.json`
  // the record happens to be written in — is what sorts it.
  it('sorts a settled run by the media type the engine sealed it with', () => {
    expect(attachmentIsLive(run)).toBe(true);
    expect(attachmentIsLive({ ...run, media_type: `${LIVE_ARTIFACT_MEDIA}; charset=utf-8` })).toBe(
      true,
    );
    expect(attachmentIsLive({ index: 0, filename: 'notes.live.ndjson' })).toBe(false);
    expect(attachmentIsDoc(run)).toBe(false);
    expect(attachmentIsPlayable(run)).toBe(false);
  });

  it.each([
    [{ index: 0, filename: 'chart.png' }, 'PNG'],
    [{ index: 0, filename: 'coverage.json', media_type: 'text/plain' }, 'JSON'],
    [{ index: 0, filename: 'report', media_type: 'application/pdf' }, 'PDF'],
    [{ index: 0, media_type: 'application/xhtml+xml' }, 'XML'],
    [{ index: 0 }, 'FILE'],
  ])('labels artifact format %j as %s', (artifact, expected) => {
    expect(artifactMedia(artifact)).toBe(expected);
  });

  it.each([
    [512, '512B'],
    [2048, '2.0KB'],
    [3 * 1024 * 1024, '3.0MB'],
    [undefined, ''],
    [-1, ''],
  ])('formats %s bytes as %j', (bytes, expected) => {
    expect(attachmentBytes(bytes)).toBe(expected);
  });
});

const turns: TranscriptTurn[] = [
  {
    turn_id: 't1',
    iterations: [
      {
        id: 'i1',
        attachments: [
          {
            index: 0,
            attachment_id: 'att-revenue',
            iteration_id: 'i1',
            filename: 'revenue.png',
            media_type: 'image/png',
            size: 2048,
          },
          {
            index: 1,
            iteration_id: 'i1',
            filename: 'notes.csv',
            media_type: 'text/csv',
            size: 1024,
          },
        ],
      },
    ],
  },
  {
    turn_id: 't2',
    iterations: [
      { id: 'i2' },
      {
        id: 'i3',
        attachments: [
          {
            index: 0,
            iteration_id: 'i3',
            filename: 'report.pdf',
            media_type: 'application/pdf',
          },
        ],
      },
    ],
  },
];

describe('collecting what a session produced', () => {
  it('flattens turn → iteration → attachment, newest first', () => {
    const list = collectArtifacts(turns);
    expect(list.map((entry) => entry.name)).toEqual(['report.pdf', 'notes.csv', 'revenue.png']);
    expect(list.map((entry) => entry.kind)).toEqual(['doc', 'doc', 'image']);
    expect(list.find((entry) => entry.name === 'revenue.png')?.attachmentId).toBe('att-revenue');
  });

  // Regression, user request: a settled run was listed in the artifacts sheet as well as
  // in the transcript, which already holds the run where it happened. The gallery carries
  // what a turn PRODUCED, so a run stays one thing in one place.
  it('leaves a settled run to the transcript, from either source', () => {
    const record: IterationAttachment = {
      index: 1,
      attachment_id: 'att-run',
      iteration_id: 'i1',
      filename: 'release.live.ndjson',
      media_type: LIVE_ARTIFACT_MEDIA,
      size: 4096,
    };
    const held: TranscriptTurn[] = [
      {
        turn_id: 't1',
        iterations: [
          { id: 'i1', attachments: [...(turns[0].iterations?.[0].attachments ?? []), record] },
        ],
      },
    ];
    expect(attachmentIsArtifact(record)).toBe(false);
    expect(collectArtifacts(held).map((entry) => entry.name)).toEqual([
      'notes.csv',
      'revenue.png',
    ]);
    expect(artifactsFromIndex([{ ...record, turn: 1 }])).toEqual([]);
  });

  // The gallery no longer has to exclude host Activity receipts: protocol 7 files
  // none, so there is nothing of the sort for `collectArtifacts` to meet.
  it('finds the exact cut named by an attachment link', () => {
    const current = collectArtifacts(turns).find((entry) => entry.name === 'revenue.png')!;
    const old = {
      ...current,
      key: 'i0:0',
      attachmentId: 'att-old',
      version: 1,
    };
    const latest = {
      ...current,
      key: 'i1:0',
      attachmentId: 'att-new',
      version: 2,
    };
    const collapsed = collapseArtifactVersions([latest, old]);

    expect(findArtifactByAttachmentId(collapsed, 'att-old')?.key).toBe('i0:0');
    expect(findArtifactByAttachmentId(collapsed, 'att-new')?.key).toBe('i1:0');
    expect(findArtifactByAttachmentId(collapsed, 'att-missing')).toBeNull();
  });

  it('counts the turn from the start of the session, not of the window', () => {
    expect(collectArtifacts(turns).map((entry) => entry.turn)).toEqual([2, 1, 1]);
    // 40 turns live before the page we hold: the newest one is turn 42.
    expect(collectArtifacts(turns, 40).map((entry) => entry.turn)).toEqual([42, 41, 41]);
  });

  it('adds up only the sizes it was told, and says nothing otherwise', () => {
    expect(artifactTotalLabel(collectArtifacts(turns))).toBe('3.0KB');
    expect(artifactTotalLabel([])).toBe('');
    expect(artifactTotalLabel(collectArtifacts([turns[1]]))).toBe('');
  });
});

describe('collapsing an artifact into its versions', () => {
  const cut = (name: string, version: number): SessionArtifact => ({
    key: `${name}:${version}`,
    kind: 'image',
    name,
    media: 'PNG',
    mediaType: 'image/png',
    size: version * 1024,
    sizeLabel: `${version}.0KB`,
    turn: version,
    iterationId: `i${version}`,
    index: 0,
    version,
  });

  it('reads the version the engine stamped, defaulting to the first cut', () => {
    const list = collectArtifacts([
      {
        iterations: [
          {
            id: 'i1',
            attachments: [
              { index: 0, filename: 'chart.png', media_type: 'image/png' },
              {
                index: 1,
                filename: 'chart.png',
                media_type: 'image/png',
                version: 4,
              },
            ],
          },
        ],
      } as unknown as TranscriptTurn,
    ]);
    expect(list.map((entry) => entry.version)).toEqual([4, 1]);
  });

  it('keeps ONE row per name, the newest cut, with the thread behind it', () => {
    const collapsed = collapseArtifactVersions([
      cut('chart.png', 2),
      cut('notes.md', 1),
      cut('chart.png', 3),
      cut('chart.png', 1),
    ]);
    expect(collapsed.map((entry) => entry.name)).toEqual(['chart.png', 'notes.md']);
    const [chart] = collapsed;
    // The primary view is the LATEST cut: its size, its turn, its bytes.
    expect(chart.version).toBe(3);
    expect(chart.turn).toBe(3);
    expect(chart.key).toBe('chart.png:3');
    // Newest first, the head included, so the dropdown is the whole thread.
    expect(chart.versions?.map((entry) => entry.version)).toEqual([3, 2, 1]);
  });
});

// Regression, user report: "I commented on the model's document, saved, and now
// instead of one there are two." The save files the SAME filename as the next
// version of the same artifact, so the rail's descriptors thread by name exactly
// as the gallery's rows do.
describe('collapseAttachmentVersions', () => {
  const cut = (
    filename: string,
    version: number,
    index: number,
    size = 100,
  ): IterationAttachment => ({
    filename,
    version,
    index,
    size,
    iteration_id: 'i1',
  });

  it('keeps ONE thread per name, newest cut first', () => {
    const threads = collapseAttachmentVersions([
      cut('README.md', 1, 0, 13_000),
      cut('chart.png', 1, 1),
      cut('README.md', 2, 2, 12_700),
    ]);
    expect(threads).toHaveLength(2);
    const [note, chart] = threads;
    // The head is the row the transcript paints: the newest cut, its own weight.
    expect(note.map((entry) => entry.version)).toEqual([2, 1]);
    expect(note[0].size).toBe(12_700);
    expect(chart).toHaveLength(1);
  });

  it('threads a descriptor that carries no version at all', () => {
    const threads = collapseAttachmentVersions([
      { filename: 'notes.md', index: 0 },
      cut('notes.md', 2, 1),
    ]);
    expect(threads).toHaveLength(1);
    expect(threads[0].map((entry) => entry.version ?? 1)).toEqual([2, 1]);
  });
});

describe('pageBySize', () => {
  const MB = 1024 * 1024;
  const page = (sizes: (number | undefined)[], pages = 1, limits = RAIL_PAGE) =>
    pageBySize(
      sizes.map((size, at) => ({ name: `a${at}.png`, size })),
      (entry) => entry.size,
      pages,
      limits,
    );

  it('stops at the COUNT bound and says what is left, with its weight', () => {
    const shown = page(Array.from({ length: 20 }, () => 1024));
    expect(shown.shown).toHaveLength(RAIL_PAGE.items);
    expect(shown.rest).toHaveLength(14);
    expect(shown.restBytes).toBe(14 * 1024);
    expect(shown.restLabel).toBe('14 more · 14.0KB');
  });

  it('stops at the BYTE bound long before the count one', () => {
    // Six 3 MB screenshots are not six thumbnails: two fit an 8 MB page.
    const shown = page([3 * MB, 3 * MB, 3 * MB, 3 * MB]);
    expect(shown.shown).toHaveLength(2);
    expect(shown.rest).toHaveLength(2);
    expect(shown.restBytes).toBe(6 * MB);
  });

  it('always shows the first artifact, however heavy it is', () => {
    // A budget that can hide the ONLY picture there is would be a broken
    // screen, not a thrifty one.
    const shown = page([64 * MB, 1024]);
    expect(shown.shown).toHaveLength(1);
    expect(shown.rest).toHaveLength(1);
  });

  it('falls back to the count bound when no size is known', () => {
    const shown = page(Array.from({ length: 9 }, () => undefined));
    expect(shown.shown).toHaveLength(RAIL_PAGE.items);
    expect(shown.restBytes).toBe(0);
    // Nothing weighed: claiming "3 more · 0B" would be a lie.
    expect(shown.restLabel).toBe('3 more');
  });

  it('buys exactly one more page of BOTH bounds per reveal', () => {
    const sizes = Array.from({ length: 20 }, () => 1024);
    expect(page(sizes, 2).shown).toHaveLength(2 * RAIL_PAGE.items);
    expect(page([3 * MB, 3 * MB, 3 * MB, 3 * MB], 2).shown).toHaveLength(4);
  });
});

// Regression: the artifacts sheet was built only from the transcript rows the
// screen held. The transcript is fetched newest-page-first, so a long session
// opened on an almost empty gallery and artifacts appeared one page at a time
// as the reader scrolled upward.
describe('the session-wide artifact index', () => {
  const rows = [
    {
      index: 0,
      iteration_id: 'i1',
      filename: 'revenue.png',
      media_type: 'image/png',
      size: 2048,
      turn: 3,
    },
    {
      index: 0,
      iteration_id: 'i9',
      filename: 'report.pdf',
      media_type: 'application/pdf',
      turn: 3,
    },
  ];

  it('reads the whole session, newest first, with the turn that made it', () => {
    const list = artifactsFromIndex(rows);
    expect(list.map((entry) => entry.name)).toEqual(['report.pdf', 'revenue.png']);
    expect(list.map((entry) => entry.turn)).toEqual([3, 3]);
    expect(list[1].key).toBe('i1:0');
    expect(list[1].sizeLabel).toBe('2.0KB');
    expect(list[0].kind).toBe('doc');
  });

  it('lists an artifact from a turn the reader never scrolled back to', () => {
    const held = collectArtifacts(turns, 40);
    const merged = mergeArtifacts(held, artifactsFromIndex(rows));
    expect(merged.map((entry) => entry.name)).toEqual([
      'report.pdf',
      'notes.csv',
      'revenue.png',
      'report.pdf',
    ]);
    // The held rows keep the iteration they hang off; the turn nobody scrolled
    // back to is the one the index adds.
    expect(merged.map((entry) => entry.iterationId)).toEqual(['i3', 'i1', 'i1', 'i9']);
    expect(merged.map((entry) => entry.turn)).toEqual([42, 41, 41, 3]);
  });
});

describe('source code', () => {
  it.each([
    ['application/octet-stream', 'council_api_przewodnik.py', true],
    ['text/x-python', 'tool.py', true],
    ['text/plain', 'main.rs', true],
    [undefined, 'App.tsx', true],
    ['text/markdown', 'notes.md', false],
    ['text/html', 'page.html', false],
    ['application/pdf', 'tool.py', false],
    ['application/octet-stream', 'model.bin', false],
  ])('reads type %s and name %s as code: %s', (media, name, expected) => {
    expect(isCodeMedia(media, name)).toBe(expected);
  });

  it('opens a recorded .py file as a document, not a plain file', () => {
    const py = { index: 0, filename: 'council_api_przewodnik.py', media_type: 'application/octet-stream' };
    expect(attachmentIsDoc(py)).toBe(true);
    expect(artifactKind(py)).toBe('doc');
    expect(docKindLabel(py.media_type, py.filename)).toBe('PY');
  });
});
