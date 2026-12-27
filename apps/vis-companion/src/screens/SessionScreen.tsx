import { useState } from 'react';

import { buildPickerKnobs, buildResponseControls } from './session/ResponseControls';
import { SessionLayout } from './session/SessionLayout';
import { useAppPicker, useAppViews, useReviewPanel, useSessionSurfaces } from './session/apps';
import { useArtifacts } from './session/artifacts';
import { useComposerPayload, useFileIntake, useRecorderOptions } from './session/attachments';
import { buildVoiceCapture, useHandsFreeVoice } from './session/capture';
import { buildComposerMarks, useCompletionState, useCompletions } from './session/completion';
import {
  buildSessionTitle, useConversation, useReadStatus, useRunningTurnState, useSessionNotices, useTurnState,
} from './session/conversation';
import { useSpeechTranscription } from './session/dictation';
import { useDraft, useDraftAttachments, useDraftStorage } from './session/draft';
import { useSessionEvents } from './session/events';
import { useSessionFiles } from './session/files';
import { buildTranscriptGestures } from './session/gestures';
import { buildHeaderModel, useHeaderActions, useSessionShortcuts } from './session/header';
import { useTranscriptHistory } from './session/history';
import { useTranscriptJump } from './session/jump';
import type { SessionScreenProps } from './session/model';
import { buildModelOptions, useModelPreferences, useResponseSettings } from './session/models';
import { useOpeningWindow, useViewportChanges } from './session/opening';
import { useEarlierTurns } from './session/paging';
import { useSessionTeam, useVisibleTurns } from './session/projection';
import { useQueuedDrafts, useTurnQueue } from './session/queue';
import {
  useFollowState, useHistoryOffset, useHistoryRequest, useReadingPlace, useTranscriptWindow,
} from './session/reading';
import { useRecordingUpdates } from './session/recordings';
import { useScrollAnchors, useTranscriptFollow, useViewportPin } from './session/scroll';
import { useSessionSubmission, useStopShortcut, useSubmissionState } from './session/submission';
import { useSessionVisit } from './session/visit';
import { useVoiceCapabilities, useVoiceState } from './session/voice';

export type { TranscriptHit } from '../lib/transcript-hit';
export type { SessionScreenHandle } from './session/model';

export function SessionScreen({ fresh: isMade = false, ...props }: SessionScreenProps) {
  const { client, sid } = props;
  // A fork has turns from the start, and a session made here gets them while the app runs. Only
  // the first visit of an empty one is fresh, and it stays so when its first turn ends.
  const isFresh = () => {
    const row = isMade ? client.cachedSession(sid) : null;
    return !!row && !row.turn_count;
  };
  const [visit, setVisit] = useState(() => ({ sid, fresh: isFresh() }));
  if (visit.sid !== sid) setVisit({ sid, fresh: isFresh() });
  const route = { ...props, isMade, fresh: visit.fresh };
  const conversation = useConversation({ route });
  const sessionNotices = useSessionNotices({ route });
  const turnState = useTurnState({ route, conversation });
  const turnQueue = useTurnQueue({ route, conversation, turnState });
  const transcriptWindow = useTranscriptWindow();
  const readStatus = useReadStatus({ route, conversation, turnState });
  const historyOffset = useHistoryOffset({ route });
  const artifacts = useArtifacts({ route, conversation, historyOffset });
  const historyRequest = useHistoryRequest({ route });
  const followState = useFollowState();
  const runningTurnState = useRunningTurnState({ route, turnState });
  const submissionState = useSubmissionState();
  const readingPlace = useReadingPlace({ route, conversation });
  const transcriptFollow = useTranscriptFollow({ transcriptWindow, followState });
  const scrollAnchors = useScrollAnchors({ followState, transcriptFollow });
  const transcriptHistory = useTranscriptHistory({
    route, conversation, sessionNotices, turnState, transcriptWindow, historyOffset, followState,
    runningTurnState, submissionState, readingPlace, transcriptFollow,
  });
  const sessionSurfaces = useSessionSurfaces({
    route, conversation, turnState, transcriptHistory,
  });
  const draft = useDraft({ route, conversation, sessionSurfaces });
  const modelPreferences = useModelPreferences({ route, draft });
  const completionState = useCompletionState({ route, conversation, draft, turnState, readStatus });
  const draftAttachments = useDraftAttachments({ route, conversation, draft, readStatus });
  const voiceState = useVoiceState({ route, draftAttachments });
  const queuedDrafts = useQueuedDrafts({
    route, conversation, draft, sessionNotices, turnState, turnQueue, completionState, draftAttachments,
  });
  const responseSettings = useResponseSettings({ route, turnState, draftAttachments });
  const sessionVisit = useSessionVisit({
    route, conversation, draft, sessionNotices, modelPreferences, turnState, turnQueue, transcriptWindow,
    historyOffset, historyRequest, draftAttachments, voiceState, followState, runningTurnState,
    readingPlace, responseSettings,
  });
  const modelOptions = buildModelOptions({ modelPreferences, responseSettings });
  useViewportPin({ followState, transcriptFollow });
  const voiceCapabilities = useVoiceCapabilities({
    route, turnState, readStatus, draftAttachments, voiceState,
  });
  const speechTranscription = useSpeechTranscription({
    route, draft, completionState, draftAttachments, voiceState, voiceCapabilities,
  });
  const sessionEvents = useSessionEvents({
    route, conversation, draft, sessionNotices, modelPreferences, turnState, turnQueue,
    historyRequest, followState, runningTurnState, queuedDrafts, submissionState, responseSettings,
    transcriptFollow, transcriptHistory,
  });
  const openingWindow = useOpeningWindow({
    conversation, turnState, transcriptWindow, followState, readingPlace, sessionVisit, transcriptFollow,
  });
  useViewportChanges({ route, draft, followState, readingPlace, transcriptFollow });
  const draftStorage = useDraftStorage({
    route, conversation, draft, sessionNotices, draftAttachments, queuedDrafts,
  });
  const recorderOptions = useRecorderOptions({
    draft, voiceState, responseSettings, modelOptions, voiceCapabilities,
  });
  const fileIntake = useFileIntake({
    route, conversation, draft, modelPreferences, readStatus, draftAttachments, voiceState,
    recorderOptions,
  });
  const composerPayload = useComposerPayload({
    route, draft, sessionNotices, draftAttachments, sessionSurfaces, voiceCapabilities, recorderOptions,
    fileIntake,
  });
  const voiceCapture = buildVoiceCapture({
    route, draft, draftAttachments, voiceState, voiceCapabilities, speechTranscription, recorderOptions,
  });
  const sessionSubmission = useSessionSubmission({
    route, conversation, draft, sessionNotices, turnState, turnQueue, completionState, draftAttachments,
    voiceState, followState, runningTurnState, queuedDrafts, submissionState, transcriptFollow,
    sessionSurfaces, speechTranscription, draftStorage, recorderOptions,
  });
  const transcriptGestures = buildTranscriptGestures({
    followState, readingPlace, transcriptFollow, scrollAnchors,
  });
  useStopShortcut({ conversation, turnState, readStatus, submissionState });
  const completions = useCompletions({ route, draft, completionState });
  const composerMarks = buildComposerMarks({ draft, draftAttachments });
  const responseControls = buildResponseControls({ modelPreferences, responseSettings, modelOptions });
  const pickerKnobs = buildPickerKnobs({ responseSettings, modelOptions, responseControls });
  const sessionTitle = buildSessionTitle({ conversation, draft, turnState });
  const visibleTurns = useVisibleTurns({
    conversation, turnState, transcriptWindow, historyOffset, readingPlace, scrollAnchors,
  });
  const sessionTeam = useSessionTeam({ route, conversation, turnState, visibleTurns });
  const appViews = useAppViews({ route, conversation, readStatus, sessionSurfaces });
  const appPicker = useAppPicker({ route, draftAttachments, sessionSurfaces, appViews });
  const reviewPanel = useReviewPanel({ route, conversation, readStatus, appViews, appPicker });
  const recordingUpdates = useRecordingUpdates({
    route, conversation, turnState, voiceCapabilities, visibleTurns, appViews,
  });
  const sessionFiles = useSessionFiles({
    conversation, draft, sessionNotices, artifacts, draftAttachments, appViews, appPicker,
  });
  const earlierTurns = useEarlierTurns({
    route, conversation, sessionNotices, turnState, transcriptWindow, historyOffset, historyRequest,
    followState, readingPlace, transcriptFollow, scrollAnchors, transcriptHistory, sessionEvents, visibleTurns,
  });
  const transcriptJump = useTranscriptJump({
    route, conversation, sessionNotices, turnState, transcriptWindow, historyOffset, historyRequest,
    followState, readingPlace, sessionVisit, transcriptFollow, scrollAnchors, transcriptHistory,
    sessionEvents, openingWindow, visibleTurns, earlierTurns,
  });
  const handsFreeVoice = useHandsFreeVoice({
    route, draft, draftAttachments, voiceState, voiceCapabilities, speechTranscription, recorderOptions,
    voiceCapture, sessionTitle,
  });
  const headerModel = buildHeaderModel({
    route, conversation, turnState, historyOffset, artifacts, responseControls, sessionTitle, sessionTeam,
  });
  const headerActions = useHeaderActions({
    route, conversation, sessionNotices, turnState, readStatus, artifacts, completionState,
    responseSettings, appPicker, transcriptJump, headerModel,
  });
  const sessionShortcuts = useSessionShortcuts({
    route, conversation, readStatus, responseSettings, transcriptFollow, voiceCapabilities, voiceCapture,
    sessionTeam, appViews, appPicker, reviewPanel, handsFreeVoice, headerModel, headerActions,
  });
  const model = {
    route, conversation, draft, sessionNotices, modelPreferences, turnState, turnQueue, transcriptWindow,
    readStatus, artifacts, historyRequest, completionState, draftAttachments, voiceState, followState,
    queuedDrafts, readingPlace, responseSettings, modelOptions, transcriptFollow, sessionSurfaces,
    voiceCapabilities, speechTranscription, draftStorage, recorderOptions, fileIntake,
    composerPayload, sessionSubmission, transcriptGestures, completions, composerMarks, responseControls,
    pickerKnobs, sessionTitle, visibleTurns, sessionTeam, appViews, appPicker, reviewPanel,
    recordingUpdates, sessionFiles, earlierTurns, transcriptJump,
    handsFreeVoice, voiceCapture, submissionState, historyOffset,
    headerModel, headerActions, sessionShortcuts,
  };
  return <SessionLayout model={model} />;
}
