// @vitest-environment jsdom
import { act, renderHook } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { useSessionFiles } from './files';

afterEach(() => {
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

// User report: the message box jumped when a preview went to the prompt on a phone.
it.each([['touch', false], ['mouse', true]])('adds a preview to the prompt with %s: focus %s', async (_, isMouse) => {
  const { matchMedia } = window;
  vi.spyOn(window, 'matchMedia').mockImplementation((query) => ({
    ...matchMedia(query), matches: isMouse && query.includes('pointer: fine'),
  }));
  const field = document.body.appendChild(document.createElement('textarea'));
  const focus = vi.spyOn(field, 'focus');
  const setPrompt = vi.fn();
  const setPanelChoice = vi.fn();
  const { result } = renderHook(() => useSessionFiles({
    conversation: { session: null },
    draft: { composerRef: { current: field }, setPrompt },
    sessionNotices: { setError: vi.fn() },
    artifacts: { closeArtifacts: vi.fn() },
    draftAttachments: { setPastes: vi.fn(), pasteCounterRef: { current: 0 } },
    appViews: { docksPanel: isMouse, panelKey: 'files-test', setSideTab: vi.fn(), setPanelChoice },
    appPicker: { setPickedAppId: vi.fn() },
  } as unknown as Parameters<typeof useSessionFiles>[0]));
  await act(async () => {
    result.current.promptDesign('Use this design', 'Preview');
    await new Promise((done) => requestAnimationFrame(done));
  });
  expect(setPrompt).toHaveBeenCalledOnce();
  if (isMouse) expect(focus).toHaveBeenCalledWith({ preventScroll: true });
  else expect(focus).not.toHaveBeenCalled();
  expect(setPanelChoice).not.toHaveBeenCalled();
  field.value = 'Draft with annotation';
  field.setSelectionRange(0, 0);
  await act(async () => {
    result.current.promptDesign('Check the image', 'Image', 'Browser');
    await new Promise((done) => requestAnimationFrame(done));
  });
  if (isMouse) expect(setPanelChoice).not.toHaveBeenCalled();
  else expect(setPanelChoice).toHaveBeenCalledWith(false);
  expect(field).toHaveFocus();
  expect(field.selectionStart).toBe(field.value.length);
});
