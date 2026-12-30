import { createContext } from 'react';
import type { LineComments } from '@/scenes/FileView/FileView';

/** The session's comments; without it, code reads without comments. */
export const CodeCommentsContext = createContext<CodeComments | null>(null);

/** The comments of the session on lines of files, and the way to send them as a prompt. */
export type CodeComments = LineComments & { onPrompt: (text: string) => void };
