import table from '../../../../contract/schema/media.json';

/** What a file is by its extension: its media type, and the Prism grammar that colours it. */
export type FileType = { media: string; language?: string };

// `contract/schema/media.json` owns the table; the gateway types attachments by the same one.
const TYPES: Readonly<Record<string, FileType>> = table['x-vis-extensions'];

/** The lower-case extension of a name, without the dot; '' when it has none. */
export function extensionOf(filename: string | null | undefined): string {
  const name = (filename ?? '').trim().toLowerCase();
  const dot = name.lastIndexOf('.');
  return dot > 0 ? name.slice(dot + 1) : '';
}

/** The row of the table for a name, or undefined for an unknown extension. */
export function fileTypeOf(filename: string | null | undefined): FileType | undefined {
  const extension = extensionOf(filename);
  return Object.hasOwn(TYPES, extension) ? TYPES[extension] : undefined;
}

/** Extension -> media type, for every row. */
export const EXTENSION_MEDIA_TYPES: Readonly<Record<string, string>> = Object.fromEntries(
  Object.entries(TYPES).map(([extension, type]) => [extension, type.media]),
);

/** Extension -> Prism language, for the rows that name one. */
export const EXTENSION_LANGUAGES: Readonly<Record<string, string>> = Object.fromEntries(
  Object.entries(TYPES).flatMap(([extension, type]) => (type.language ? [[extension, type.language]] : [])),
);
