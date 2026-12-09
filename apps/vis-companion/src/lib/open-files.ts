/** A file open in the side panel, and the line its last press named. */
export type OpenFile = { path: string; line?: number };

/** The open files after a press on `file`: a new tab at the end, or the same tab at the new line. */
export function withOpenFile(files: OpenFile[], file: OpenFile): OpenFile[] {
  return files.some((open) => open.path === file.path)
    ? files.map((open) => (open.path === file.path ? file : open))
    : [...files, file];
}

/** The tab to show after `path` closes: its right neighbour, else its left one. */
export function nextActiveFile(files: OpenFile[], path: string, active: string | null): string | null {
  if (active !== path) return active;
  const at = files.findIndex((open) => open.path === path);
  const rest = files.filter((open) => open.path !== path);
  return rest[Math.min(at, rest.length - 1)]?.path ?? null;
}
