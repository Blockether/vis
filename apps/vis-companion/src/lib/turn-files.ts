import { createContext, type ReactNode } from 'react';

import { attachmentIsDoc, attachmentIsReference, collapseAttachmentVersions, isVisualization, isZipMedia } from './artifacts';
import type { IterationAttachment } from './wire.generated';

/** One document that a turn attached, with all its versions, newest first. */
export interface TurnFile {
  name: string;
  versions: IterationAttachment[];
}

/** A file named in the text, and the version that the text means. */
export interface FileMention {
  file: TurnFile;
  at: number;
}

/** The files of the turn around this text. Markdown shows a link to one of them as a file. */
export const TurnFilesContext = createContext<{
  files: TurnFile[];
  link: (mention: FileMention, label: string, hasMark: boolean) => ReactNode;
} | null>(null);

/** A document that a link can stand for. A visualization keeps its preview in place. */
export function isLinkedFile(entry: IterationAttachment): boolean {
  // The app never downloads a file that only the gateway machine keeps.
  return !!entry.iteration_id && !attachmentIsReference(entry) && (attachmentIsDoc(entry) || isZipMedia(entry.media_type, entry.filename)) &&
    !isVisualization(entry.filename, entry.media_type);
}

export function turnFiles(attachments: IterationAttachment[]): TurnFile[] {
  return collapseAttachmentVersions(attachments.filter(isLinkedFile))
    .map((versions) => ({ name: versions[0].filename || 'document', versions }));
}

export function holdsFile(files: TurnFile[], entry: IterationAttachment): boolean {
  return files.some((file) => file.versions.some(
    (cut) => cut.iteration_id === entry.iteration_id && cut.index === entry.index));
}

function decoded(href: string): string {
  try {
    return decodeURIComponent(href);
  } catch {
    return href;
  }
}

export function fileOfName(files: TurnFile[], name: string): FileMention | null {
  const file = files.find((entry) => entry.name === name);
  return file ? { file, at: 0 } : null;
}

/** The file behind `attachment://<id>`, `a.txt` or `./a.txt`. Another path names a file on disk. */
export function fileOfHref(files: TurnFile[], href: string): FileMention | null {
  const id = /^attachment:(?:\/\/)?(.+)$/i.exec(href)?.[1].toLowerCase();
  if (!id) return fileOfName(files, decoded(href).replace(/^\.\//, ''));
  for (const file of files) {
    const at = file.versions.findIndex((cut) => cut.attachment_id?.toLowerCase() === id);
    if (at >= 0) return { file, at };
  }
  return null;
}

const FENCED = /^ {0,3}(`{3,}|~{3,})[^\n]*\n[\s\S]*?(?:^ {0,3}\1[`~]*[ \t]*$|(?![\s\S]))/gm;
const NAMED = /(?<!!)\[[^\]]*\]\((?:<([^>\n]+)>|([^)\s]+))|`([^`\n]+)`/g;

/** The names of the files that this Markdown links or names in inline code. */
export function mentionedFiles(files: TurnFile[], markdown: string): Set<string> {
  const names = new Set<string>();
  if (!files.length) return names;
  for (const [, wrapped, href, code] of markdown.replace(FENCED, '').matchAll(NAMED)) {
    const found = code ? fileOfName(files, code.trim()) : fileOfHref(files, wrapped ?? href);
    if (found) names.add(found.file.name);
  }
  return names;
}
