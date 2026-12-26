import type { ReactNode, Ref } from 'react';
import type { GatewayClient, TranscriptSearchTarget } from '../../lib/gateway';
import type { SessionSubscriptionHub } from '../../lib/subscriptions';
import type { TranscriptHit } from '../../lib/transcript-hit';
import type { buildPickerKnobs, buildResponseControls } from './ResponseControls';
import type { useAppPicker, useAppViews, useReviewPanel, useSessionSurfaces } from './apps';
import type { useArtifacts } from './artifacts';
import type { useComposerPayload, useFileIntake, useRecorderOptions } from './attachments';
import type { buildVoiceCapture, useHandsFreeVoice } from './capture';
import type { buildComposerMarks, useCompletionState, useCompletions } from './completion';
import type {
  buildSessionTitle, useConversation, useReadStatus, useRunningTurnState, useSessionNotices, useTurnState,
} from './conversation';
import type { useSpeechTranscription } from './dictation';
import type { useDraft, useDraftAttachments, useDraftStorage } from './draft';
import type { useSessionEvents } from './events';
import type { useSessionFiles } from './files';
import type { buildTranscriptGestures } from './gestures';
import type { buildHeaderModel, useHeaderActions, useSessionShortcuts } from './header';
import type { useTranscriptHistory } from './history';
import type { useTranscriptJump } from './jump';
import type { buildModelOptions, useModelPreferences, useResponseSettings } from './models';
import type { useOpeningWindow } from './opening';
import type { useEarlierTurns } from './paging';
import type { useSessionTeam, useVisibleTurns } from './projection';
import type { useQueuedDrafts, useTurnQueue } from './queue';
import type {
  useFollowState, useHistoryOffset, useHistoryRequest, useReadingPlace, useTranscriptWindow,
} from './reading';
import type { useRecordingUpdates } from './recordings';
import type { useScrollAnchors, useTranscriptFollow } from './scroll';
import type { useSessionSubmission, useSubmissionState } from './submission';
import type { useSessionVisit } from './visit';
import type { useVoiceCapabilities, useVoiceState } from './voice';

export type SessionScreenHandle = {
  revealHit(hit: TranscriptHit): Promise<boolean>;
  clearHit(): void;
};

export interface SessionScreenProps {
  ref?: Ref<SessionScreenHandle>;
  client: GatewayClient;
  subscriptions: SessionSubscriptionHub;
  sid: string;
  searchTarget?: TranscriptSearchTarget;
  onBack: () => void;
  navigation?: ReactNode;
  onOpenSession: (sid: string, fresh?: boolean) => void;
  /** Says the parent of this session, or null: the shell's way back from a subagent session goes there. */
  onParent?: (sid: string, parentId: string | null) => void;
  onOpenParent?: (sid: string) => void;
  /** Open this gateway's settings, where provider accounts and OAuth live; an id focuses one provider. */
  onManageProviders?: (providerId?: string) => void;
  fresh?: boolean;
  /** The nonce of a Talk link (the Action Button). A new value requests hands-free voice once. */
  talk?: string;
}

export interface SessionParts {
  /** `isMade`: the reader just made or forked it. `fresh`: it also has no turns yet. */
  route: SessionScreenProps & { isMade: boolean; fresh: boolean };
  conversation: ReturnType<typeof useConversation>;
  draft: ReturnType<typeof useDraft>;
  sessionNotices: ReturnType<typeof useSessionNotices>;
  modelPreferences: ReturnType<typeof useModelPreferences>;
  turnState: ReturnType<typeof useTurnState>;
  turnQueue: ReturnType<typeof useTurnQueue>;
  transcriptWindow: ReturnType<typeof useTranscriptWindow>;
  readStatus: ReturnType<typeof useReadStatus>;
  historyOffset: ReturnType<typeof useHistoryOffset>;
  artifacts: ReturnType<typeof useArtifacts>;
  historyRequest: ReturnType<typeof useHistoryRequest>;
  completionState: ReturnType<typeof useCompletionState>;
  draftAttachments: ReturnType<typeof useDraftAttachments>;
  voiceState: ReturnType<typeof useVoiceState>;
  followState: ReturnType<typeof useFollowState>;
  runningTurnState: ReturnType<typeof useRunningTurnState>;
  queuedDrafts: ReturnType<typeof useQueuedDrafts>;
  submissionState: ReturnType<typeof useSubmissionState>;
  readingPlace: ReturnType<typeof useReadingPlace>;
  responseSettings: ReturnType<typeof useResponseSettings>;
  sessionVisit: ReturnType<typeof useSessionVisit>;
  modelOptions: ReturnType<typeof buildModelOptions>;
  transcriptFollow: ReturnType<typeof useTranscriptFollow>;
  scrollAnchors: ReturnType<typeof useScrollAnchors>;
  transcriptHistory: ReturnType<typeof useTranscriptHistory>;
  sessionSurfaces: ReturnType<typeof useSessionSurfaces>;
  voiceCapabilities: ReturnType<typeof useVoiceCapabilities>;
  speechTranscription: ReturnType<typeof useSpeechTranscription>;
  sessionEvents: ReturnType<typeof useSessionEvents>;
  openingWindow: ReturnType<typeof useOpeningWindow>;
  draftStorage: ReturnType<typeof useDraftStorage>;
  recorderOptions: ReturnType<typeof useRecorderOptions>;
  fileIntake: ReturnType<typeof useFileIntake>;
  composerPayload: ReturnType<typeof useComposerPayload>;
  voiceCapture: ReturnType<typeof buildVoiceCapture>;
  sessionSubmission: ReturnType<typeof useSessionSubmission>;
  transcriptGestures: ReturnType<typeof buildTranscriptGestures>;
  completions: ReturnType<typeof useCompletions>;
  composerMarks: ReturnType<typeof buildComposerMarks>;
  responseControls: ReturnType<typeof buildResponseControls>;
  pickerKnobs: ReturnType<typeof buildPickerKnobs>;
  sessionTitle: ReturnType<typeof buildSessionTitle>;
  visibleTurns: ReturnType<typeof useVisibleTurns>;
  sessionTeam: ReturnType<typeof useSessionTeam>;
  appViews: ReturnType<typeof useAppViews>;
  appPicker: ReturnType<typeof useAppPicker>;
  reviewPanel: ReturnType<typeof useReviewPanel>;
  recordingUpdates: ReturnType<typeof useRecordingUpdates>;
  sessionFiles: ReturnType<typeof useSessionFiles>;
  earlierTurns: ReturnType<typeof useEarlierTurns>;
  transcriptJump: ReturnType<typeof useTranscriptJump>;
  handsFreeVoice: ReturnType<typeof useHandsFreeVoice>;
  headerModel: ReturnType<typeof buildHeaderModel>;
  headerActions: ReturnType<typeof useHeaderActions>;
  sessionShortcuts: ReturnType<typeof useSessionShortcuts>;
}

export type SessionViewModel = Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'sessionNotices' | 'modelPreferences' | 'turnState' |
  'turnQueue' | 'transcriptWindow' | 'readStatus' | 'artifacts' | 'historyRequest' | 'completionState'
  | 'draftAttachments' | 'voiceState' | 'followState' | 'queuedDrafts' | 'readingPlace' |
  'responseSettings' | 'modelOptions' | 'transcriptFollow' | 'sessionSurfaces' |
  'voiceCapabilities' | 'speechTranscription' | 'draftStorage' | 'recorderOptions' | 'fileIntake' |
  'composerPayload' | 'sessionSubmission' | 'transcriptGestures' | 'completions' | 'composerMarks' |
  'responseControls' | 'pickerKnobs' | 'sessionTitle' | 'visibleTurns' | 'sessionTeam' | 'appViews' |
  'appPicker' | 'reviewPanel' | 'recordingUpdates' | 'sessionFiles' | 'historyOffset' |
  'earlierTurns' | 'transcriptJump' | 'handsFreeVoice' | 'voiceCapture' | 'submissionState' | 'headerModel' | 'headerActions' |
  'sessionShortcuts'
>;
