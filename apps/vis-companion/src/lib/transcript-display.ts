/** How the transcript reads a code block. There is one way to show a trace. */
import type { TranscriptBlock } from './types';

type CodeBlock = Pick<TranscriptBlock, 'block_kind' | 'display_language' | 'tag'>;

/** Only blocks stored without a `block_kind` have an implicit language. */
export function formCodeLanguage(block: CodeBlock): string {
  return block.display_language?.trim() || (block.block_kind ? '' : 'python');
}

/** Code of the session runtime, also in blocks stored without a `block_kind`. */
export function isRuntimeCodeBlock(block: CodeBlock): boolean {
  if (block.block_kind) return block.block_kind === 'code';
  return block.tag !== 'user-bash' && formCodeLanguage(block) === 'python';
}
