/** How the transcript reads a code block. There is one way to show a trace. */
import type { TranscriptForm } from './types';

/** Only forms from the old wire shape have an implicit language. */
export function formCodeLanguage(form: TranscriptForm): string {
  return form.display_language?.trim() || (form.block_kind ? '' : 'python');
}

/** Read code blocks from current and old transcripts and events. */
export function isRuntimeCodeBlock(form: TranscriptForm): boolean {
  if (form.block_kind) return form.block_kind === 'code';
  return form.tag !== 'user-bash' && formCodeLanguage(form) === 'python';
}
