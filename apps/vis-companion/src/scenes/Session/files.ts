import { useCallback, useMemo, useState } from 'react';
import { fileComment, type FileComment } from '@/lib/file-comments';
import { returnFocus } from '@/lib/keyboard';
import { nextActiveFile, type OpenFile, withOpenFile } from '@/lib/open-files';
import { designAnnotation, type AnnotationSource } from '@/lib/paste';
import { useVisitState } from '@/lib/review-memory';
import type { SessionParts } from './model';

export function useSessionFiles({
  conversation: { session },
  draft: { composerRef, setPrompt },
  sessionNotices: { setError },
  artifacts: { closeArtifacts },
  draftAttachments: { setPastes },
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
  // Keep the same tabs when the sidebar moves over the transcript.
  const [openFiles, setOpenFiles] = useVisitState<OpenFile[]>(`${panelKey}:files`, []);
  const [activeFile, setActiveFile] = useVisitState<string | null>(`${panelKey}:active`, null);
  const openPath = useCallback((path: string, line?: number) => {
    setError(null);
    setPickedAppId(null);
    setSideTab('files');
    setPanelChoice(true);
    setOpenFiles((files) => withOpenFile(files, { path, line }));
    setActiveFile(path);
  }, [
    setOpenFiles, setActiveFile, setPickedAppId, setPanelChoice,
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
    const annotation = designAnnotation(text, label, source);
    setPastes(current => new Map(current).set(annotation.id, annotation));
    setPrompt(current => current.trim() === text ? annotation.token :
      [current.trimEnd(), annotation.token].filter(Boolean).join(' '));
    if (source === 'Browser') {
      if (!docksPanel) setPanelChoice(false);
      requestAnimationFrame(() => {
        const editor = composerRef.current;
        if (!editor) return;
        editor.focus({ preventScroll: true });
        editor.setSelectionRange(editor.value.length, editor.value.length);
      });
    } else requestAnimationFrame(() => returnFocus(composerRef.current));
  }, [closeArtifacts, setPrompt, setPastes, composerRef, docksPanel, setPanelChoice]);

  return {
    sessionRoots, openFiles, setOpenFiles, activeFile, setActiveFile, openPath,
    closeFile, fileComments, addFileComment, dropFileComment, promptFileComments, codeComments,
    promptDesign, promptReviewComments: appendToPrompt,
  };
}
