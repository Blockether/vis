import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import type { ComposerMark } from '../../components/ComposerMarks';
import type { PendingAttachment } from '../../lib/attachments';
import { onExtensionsReloaded } from '../../lib/gateway';
import { designLabel, fileReferences } from '../../lib/paste';
import { promptHistory, type PromptHistorySource, type PromptRecall } from '../../lib/prompt-history';
import type { SlashCommand } from '../../lib/types';
import type { FileSuggestion } from '../../lib/wire.generated';
import type { SessionParts } from './model';

const FALLBACK_SLASHES: SlashCommand[] = [
  {
    name: '/new-session',
    doc: 'Create a new session. Optional text starts its first turn.',
  },
  { name: '/sessions', doc: 'Return to the session list.' },
  { name: '/rename', doc: "Rename this session's title." },
  {
    name: '/cd',
    doc: "Show or change the session's filesystem root (the directory Vis works in).",
  },
  {
    name: '/reload',
    doc: 'Reload extensions, skills, prompts, and context files.',
  },
];

const NO_SLASHES: SlashCommand[] = [];

function mergeSlashCommands(remote: SlashCommand[]): SlashCommand[] {
  const byName = new Map<string, SlashCommand>();
  for (const command of [...FALLBACK_SLASHES, ...remote]) {
    if (command.name !== '/help') byName.set(command.name, command);
  }
  return [...byName.values()].sort((a, b) => a.name.localeCompare(b.name));
}

function slashCommandMatches(command: SlashCommand, query: string): boolean {
  const name = command.name.toLowerCase();
  if (name.startsWith(query)) return true;
  if (!name.startsWith('/skill:') || !query.startsWith('/')) return false;
  return name.slice('/skill:'.length).startsWith(query.slice(1));
}

// `@` file-mention trigger, mirroring the TUI trigger rule
// VERBATIM: the `@` must begin a word (start of text or right after whitespace),
// and `@@` escapes to a literal `@`. `head` is the input text up to the caret.
const FILE_MENTION_REGEX = /(?:^|\s)@(?!@)(\S*)$/;

function fileMentionAt(head: string): { query: string; at: number } | null {
  const match = FILE_MENTION_REGEX.exec(head);
  if (!match) return null;
  const query = match[1] ?? '';
  return { query, at: head.length - query.length - 1 };
}

// Only a picker selection creates a file directive. Insert it visibly so drafts,
// edits and submissions share the same text; arbitrary `@words` stay literal.
function applyFileMention(
  text: string,
  caret: number,
  path: string,
): { text: string; caret: number } {
  const head = text.slice(0, caret);
  const mention = fileMentionAt(head);
  if (!mention) return { text, caret };
  const before = text.slice(0, mention.at);
  const after = text.slice(caret);
  const token = `[Attached File: ${path}]${/^\s/.test(after) ? '' : ' '}`;
  return { text: before + token + after, caret: before.length + token.length };
}

export function useCompletionState({
  route: { client, sid },
  conversation: { turns },
  draft: { prompt },
  turnState: { runningTurn },
  readStatus: { isActive },
}: Pick<SessionParts, 'route' | 'conversation' | 'draft' | 'turnState' | 'readStatus'>) {
  const [catalog, setCatalog] = useState<{ sid: string; commands: SlashCommand[] } | null>(null);
  const slashCommands = catalog?.sid === sid ? catalog.commands : client.isMember ? NO_SLASHES : FALLBACK_SLASHES;
  const [slashIndex, setSlashIndex] = useState(0);
  const [slashDismissed, setSlashDismissed] = useState(false);
  // Earlier prompts for ↑/↓ recall, and the current recall position (#372).
  const recallHistory = useMemo(() => {
    const saveable = new Set(
      slashCommands
        .filter((command) => command.saveable)
        .map((command) => command.name.replace(/^\//, '').toLowerCase()),
    );
    const sources: PromptHistorySource[] = [...turns];
    if (runningTurn && !turns.some((turn) => turn.turn_id === runningTurn.id))
      sources.push({ turn_id: runningTurn.id, request: runningTurn.request, request_kind: runningTurn.requestKind });
    return promptHistory(sources, saveable);
  }, [slashCommands, turns, runningTurn]);
  const promptRecallRef = useRef<PromptRecall | null>(null);
  // The draft's attachments that the first ↑ put aside, given back with its text.
  const recallDraftRef = useRef<{ attachments: PendingAttachment[]; counter: number } | null>(null);
  const [caret, setCaret] = useState(0);
  const [fileSuggestions, setFileSuggestions] = useState<FileSuggestion[]>([]);
  const [fileIndex, setFileIndex] = useState(0);
  const [fileDismissed, setFileDismissed] = useState(false);

  // The composer and the session menu share the session’s command list.
  const slashMode = prompt.trimStart().startsWith('/');
  const slashRead = useRef<AbortController | null>(null);
  const refreshSlashCommands = useCallback(() => {
    slashRead.current?.abort();
    if (client.isMember) return;
    const controller = new AbortController();
    slashRead.current = controller;
    void client.slashes(sid, controller.signal).then((commands) => {
      if (!controller.signal.aborted) setCatalog({ sid, commands: mergeSlashCommands(commands) });
    }).catch(() => undefined);
  }, [client, sid]);
  useEffect(() => {
    if (!isActive) return;
    const off = onExtensionsReloaded(client.base, refreshSlashCommands, sid);
    return () => {
      off();
      slashRead.current?.abort();
    };
  }, [client.base, isActive, refreshSlashCommands, sid]);
  useEffect(() => {
    if (isActive && slashMode) refreshSlashCommands();
  }, [isActive, slashMode, refreshSlashCommands]);

  return {
    slashCommands, slashIndex, setSlashIndex, slashDismissed, setSlashDismissed, recallHistory,
    promptRecallRef, recallDraftRef, caret, setCaret, fileSuggestions, setFileSuggestions, fileIndex,
    setFileIndex, fileDismissed, setFileDismissed, refreshSlashCommands,
  };
}

export function useCompletions({
  route: { client, sid },
  draft: { composerRef, prompt, setPrompt },
  completionState: {
    slashCommands, slashIndex, setSlashIndex, slashDismissed, setSlashDismissed, caret, setCaret,
    fileSuggestions, setFileSuggestions, fileIndex, setFileIndex, fileDismissed, setFileDismissed,
  },
}: Pick<SessionParts, 'route' | 'draft' | 'completionState'>) {
  const slashText = prompt.trimStart();
  const slashOpen =
    !slashDismissed &&
    slashText.startsWith('/') &&
    !slashText.startsWith('//') &&
    !slashText.includes('\n');
  const slashQuery = slashText.toLowerCase();
  const slashMatches = slashOpen
    ? slashCommands.filter((command) => slashCommandMatches(command, slashQuery))
    : [];
  const selectedSlash = slashMatches[Math.min(slashIndex, Math.max(0, slashMatches.length - 1))];

  function completeSlash(command: SlashCommand) {
    const noArgs = command.name === '/sessions';
    const completed = command.name + (noArgs ? '' : ' ');
    setPrompt(completed);
    setSlashIndex(0);
    setSlashDismissed(noArgs);
    requestAnimationFrame(() => {
      const element = composerRef.current;
      if (!element) return;
      // Park the caret at the end of the completed command. Mirrors completeFile:
      // without this, iOS keeps the native selection where "/" was (inside the
      // freshly written word), so the virtual keyboard fires autocorrect and
      // inserts at the wrong spot when a command is tapped rather than Enter-ed.
      element.setSelectionRange(completed.length, completed.length);
      setCaret(completed.length);
    });
  }

  // `@` file-mention picker — the SAME fuzzy index the TUI composer uses,
  // served by GET /v1/sessions/:sid/suggest. The trigger smarts live here (never
  // the gateway), so a literal `@@` is never endangered.
  const caretPos = Math.min(caret, prompt.length);
  const fileMention = !slashOpen ? fileMentionAt(prompt.slice(0, caretPos)) : null;
  const fileOpen = fileMention !== null && !fileDismissed;
  const fileQuery = fileMention?.query ?? '';
  const fileMatches = fileOpen ? fileSuggestions : [];
  const selectedFile = fileMatches[Math.min(fileIndex, Math.max(0, fileMatches.length - 1))];

  useEffect(() => {
    // `fileMatches` above already renders nothing while the menu is closed, so
    // this effect never has to clear suggestion state.
    if (!fileOpen) return;
    const controller = new AbortController();
    const timer = window.setTimeout(() => {
      void client
        .suggestFiles(sid, fileQuery, controller.signal)
        .then((rows) => setFileSuggestions(rows))
        .catch(() => {
          /* keep the last rows on a transient failure */
        });
    }, 90);
    return () => {
      controller.abort();
      window.clearTimeout(timer);
    };
  }, [client, sid, fileOpen, fileQuery, setFileSuggestions]);

  function completeFile(path: string) {
    const textarea = composerRef.current;
    const spliced = applyFileMention(
      textarea?.value ?? prompt,
      textarea?.selectionStart ?? caretPos,
      path,
    );
    setPrompt(spliced.text);
    setFileIndex(0);
    setFileDismissed(true);
    requestAnimationFrame(() => {
      const element = composerRef.current;
      if (element?.value !== spliced.text) return;
      element.setSelectionRange(spliced.caret, spliced.caret);
      setCaret(spliced.caret);
    });
  }

  return { slashText, slashMatches, selectedSlash, completeSlash, fileMatches, selectedFile, completeFile };
}

export function buildComposerMarks({
  draft: { attachments, prompt },
  draftAttachments: { pastes },
}: Pick<SessionParts, 'draft' | 'draftAttachments'>) {
  const pasteMarkers = new Set(prompt.match(/\[Pasted #\d+: [^\]]*\]/g));
  const activePastes = Array.from(pastes.values()).filter((paste) => pasteMarkers.has(paste.token));
  // A picture or paste whose marker is in the text is a chip there; only the rest stay on the shelf.
  const promptImages = new Set(prompt.match(/\[IMAGE #\d+\]/g));
  const isChip = (attachment: PendingAttachment) =>
    Boolean(attachment.reference && promptImages.has(attachment.reference) && attachment.media_type.startsWith('image/'));
  const composerMarks: ComposerMark[] = [
    ...Array.from(fileReferences(prompt), ({ token, path }): ComposerMark => ({ kind: 'file', token, name: path })),
    ...attachments.filter(isChip).map((attachment): ComposerMark => ({
      kind: 'image',
      id: attachment.id,
      token: attachment.reference ?? '',
      name: attachment.filename,
      src: attachment.previewUrl,
    })),
    ...activePastes.map((paste): ComposerMark => ({
      kind: 'paste',
      id: paste.id,
      token: paste.token,
      name: designLabel(paste.token) ?? `pasted block ${paste.id}`,
    })),
  ];
  const shelvedAttachments = attachments.filter((attachment) => !isChip(attachment));

  return { composerMarks, shelvedAttachments };
}
