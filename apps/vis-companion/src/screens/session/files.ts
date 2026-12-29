import { useCallback, useMemo, useState } from 'react';
import { fileComment, type FileComment } from '../../lib/file-comments';
import { returnFocus } from '../../lib/keyboard';
import { nextActiveFile, type OpenFile, withOpenFile } from '../../lib/open-files';
import { designAnnotation, type AnnotationSource } from '../../lib/paste';
import { useVisitState } from '../../lib/review-memory';
import type { SessionParts } from './model';

export function useSessionFiles({
  conversation: { session },
  draft: { composerRef, setPrompt },
  sessionNotices: { setError },
  artifacts: { closeArtifacts },
  draftAttachments: { setPastes, pasteCounterRef },
  appViews: { docksPanel, panelKey, setSideTab, setPanelChoice },
  appPicker: { setPickedAppId },
}: Pick<SessionParts,
  'conversation' | 'draft' | 'sessionNotices' | 'artifacts' | 'draftAttachments' | 'appViews' |
  'appPicker'
>) {
  // A path is shortened the same way wherever it appears, so the screen resolves
  // the roots ONCE: the live ticker's own label reads them here, and the activity
  // axis, four memoized components below, reads the same roots from the context.
  const sessionRoots = useMemo(
    () => [session?.root],
    [session?.root],
  );
  // A PATH IN THIS TRANSCRIPT IS READ HERE, AND OPENED THERE. The device reading the
  // session rarely holds the tree the row names, so the press first shows the file
  // itself — the gateway reads a bounded window and the sheet stands at the line the
  // press named. The editor on the machine that ran the step is one band button
  // further in, where it helps whoever is sitting at that machine.
  // A wide screen opens the file in a tab of the side panel, beside the transcript.
  const [previewed, setPreviewed] = useState<{ path: string; line?: number } | null>(null);
  const [openFiles, setOpenFiles] = useVisitState<OpenFile[]>(`${panelKey}:files`, []);
  const [activeFile, setActiveFile] = useVisitState<string | null>(`${panelKey}:active`, null);
  const openPath = useCallback((path: string, line?: number) => {
    setError(null);
    if (!docksPanel) {
      setPreviewed({ path, line });
      return;
    }
    setPickedAppId(null);
    setSideTab('files');
    setPanelChoice(true);
    setOpenFiles((files) => withOpenFile(files, { path, line }));
    setActiveFile(path);
  }, [
    docksPanel, setPreviewed, setOpenFiles, setActiveFile, setPickedAppId, setPanelChoice,
    setSideTab, setError,
  ]);
  const closeFile = (path: string) => {
    setActiveFile(nextActiveFile(openFiles, path, activeFile));
    setOpenFiles(openFiles.filter((file) => file.path !== path));
  };
  // Comments on lines of open files. They stay when a tab closes; a prompt takes them all.
  const [fileComments, setFileComments] = useState<FileComment[]>([]);
  const addFileComment = useCallback((comment: Omit<FileComment, 'id'>) => {
    const next = fileComment(comment);
    setFileComments((comments) => [...comments, next]);
  }, []);
  const dropFileComment = useCallback((id: string) => {
    setFileComments((comments) => comments.filter((comment) => comment.id !== id));
  }, []);
  const appendToPrompt = useCallback((text: string) => {
    setPrompt((current) => [current.trimEnd(), text].filter(Boolean).join('\n\n'));
    requestAnimationFrame(() => returnFocus(composerRef.current));
  }, [setPrompt, composerRef]);
  const promptFileComments = useCallback((text: string) => {
    appendToPrompt(text);
    setFileComments([]);
  }, [appendToPrompt]);
  const codeComments = useMemo(() => ({
    comments: fileComments, onAdd: addFileComment, onDrop: dropFileComment, onPrompt: promptFileComments,
  }), [fileComments, addFileComment, dropFileComment, promptFileComments]);
  const promptDesign = useCallback((text: string, label: string, source?: AnnotationSource) => {
    closeArtifacts();
    const annotation = designAnnotation(++pasteCounterRef.current, text, label, source);
    setPastes(current => new Map(current).set(annotation.id, annotation));
    setPrompt(current => current.trim() === text ? annotation.token :
      [current.trimEnd(), annotation.token].filter(Boolean).join(' '));
    requestAnimationFrame(() => returnFocus(composerRef.current));
  }, [closeArtifacts, setPrompt, pasteCounterRef, setPastes, composerRef]);

  return {
    sessionRoots, previewed, setPreviewed, openFiles, setOpenFiles, activeFile, setActiveFile, openPath,
    closeFile, fileComments, addFileComment, dropFileComment, promptFileComments, codeComments,
    promptDesign, promptReviewComments: appendToPrompt,
  };
}
