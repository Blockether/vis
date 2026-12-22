// @vitest-environment jsdom
import { renderHook } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { attachmentFeature } from '../../lib/attachment-fixtures';
import { useComposerPayload } from './attachments';

it('stages a captured image without a second confirmation in the composer', async () => {
  const stageAttachments = vi.fn();
  const setComposerNotice = vi.fn();
  const parts = {
    route: {}, draft: { attachments: [] }, sessionNotices: {}, sessionSurfaces: {},
    draftAttachments: { stageAttachments, setComposerNotice, intakeGenerationRef: { current: 1 } },
    voiceCapabilities: { capabilities: { features: { attachments: attachmentFeature } } },
    recorderOptions: {}, fileIntake: {},
  };
  const { result } = renderHook(() => useComposerPayload(parts as unknown as Parameters<typeof useComposerPayload>[0]));
  await result.current.attachCapturedImage(new Blob(['image'], { type: 'image/png' }), 'Diagram.png');
  expect(stageAttachments).toHaveBeenCalledWith([expect.objectContaining({ filename: 'Diagram.png' })], attachmentFeature.max_files);
  expect(setComposerNotice).not.toHaveBeenCalledWith(expect.any(String));
});
