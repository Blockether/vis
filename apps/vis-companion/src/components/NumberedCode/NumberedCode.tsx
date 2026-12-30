import { type CodeLines } from '@/lib/view-detail';
import { SyntaxCodeBlock } from '@/components/SyntaxCodeBlock/SyntaxCodeBlock';

export function NumberedCode({ text, language, start_line, marks }: CodeLines & { text: string; language?: string }) {
  return <SyntaxCodeBlock value={text} language={language ?? 'text'} startLine={start_line} lineMarks={marks} compact bare frameless />;
}
