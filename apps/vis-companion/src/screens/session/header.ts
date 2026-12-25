import { onSpaceChange, revealSpace } from '../../lib/space-changes';
import { useDeskRail } from '../../lib/fit-rows';
import { removeInBackground } from '../sessions/background-delete';
import { useEffect, useEffectEvent, useRef } from 'react';
import { waitLine } from '../../components/agent-team';
import type { SessionHeaderCommands, SessionHeaderModel } from '../../components/SessionHeader';
import { agentHop, arrowsTaken } from '../../components/agent-navigation';
import type { AnchorBox } from '../../lib/anchored-menu';
import { useCommands } from '../../lib/command-registry';
import { isFavorite } from '../../lib/favorites';
import { goalNote } from '../../lib/goal-note';
import { sessionSpaces } from '../../lib/fleet';
import type { TranscriptSearchTarget } from '../../lib/gateway';
import type { HeldTurn } from '../../lib/types';
import type { Session } from '../../lib/wire.generated';
import type { SessionParts } from './model';

/** An achieved goal is past from the next message on. A cleared one is past at once. */
function isPastGoal(goal: Session['goal'] | undefined, turns: readonly HeldTurn[]) {
  if (goal?.status !== 'complete') return goal?.status === 'cleared';
  const last = turns.filter((turn) => turn.status !== 'queued').at(-1)?.turn_id;
  return !last || goal.history?.at(-1)?.turn_id !== last;
}

export function buildHeaderModel({
  route: { sid },
  conversation: { session, turns },
  turnState: { sessionGoal },
  historyOffset: { earlierRemaining },
  artifacts: { artifactsOpen, artifacts },
  responseControls: { modelLabel },
  sessionTitle: { title },
  sessionTeam: { team },
}: Pick<SessionParts,
  'route' | 'conversation' | 'turnState' | 'historyOffset' | 'artifacts' | 'responseControls' |
  'sessionTitle' | 'sessionTeam'
>) {
  // A subagent session takes no input.
  const isSubagent = session?.agent?.role === 'subagent';
  // A subagent task with `after` starts when those tasks complete. Until then, its screen says which.
  const selfAgent = isSubagent ? team.agents.find((agent) => agent.session_id === sid) : undefined;
  const waitNote = selfAgent ? waitLine(selfAgent, team.agents) : undefined;
  const headerModel: SessionHeaderModel = {
    title,
    sessionId: sid,
    artifacts: {
      count: artifacts.length,
      hasHistory: earlierRemaining > 0 || (session?.turn_count ?? 0) > 0,
      isOpen: artifactsOpen,
    },
    goal: sessionGoal,
    isGoalPast: isPastGoal(sessionGoal, turns),
    // Only a route on one of several accounts names one (`provider@label/model`).
    route: modelLabel?.includes('@') ? modelLabel : null,
  };

  return { isSubagent, waitNote, headerModel };
}

export function useSessionSpaces(
  client: SessionParts['route']['client'],
  sid: string,
  session: SessionParts['conversation']['session'],
  setSession: SessionParts['conversation']['setSession'],
  disabled: boolean,
  onBack: () => void,
  setError: (message: string) => void,
) {
  // A narrow window holds one pane, so the list shows only after the session is left.
  const isDesk = useDeskRail();
  useEffect(() => onSpaceChange((base, row) => {
    if (client.base === base && row.id === sid) {
      setSession(held => held && held.id === sid && held.project_id === row.project_id
        ? { ...held, space_ids: row.space_ids } : held);
    }
  }), [client, sid, setSession]);
  return session?.id === sid && !disabled
    ? {
      client, session, update: setSession,
      show: () => {
        const spaces = sessionSpaces(session);
        if (spaces.length === 0) return;
        if (!spaces.some((id) => revealSpace(id))) setError('This Space is not in the session list now.');
        else if (!isDesk) onBack();
      },
    } : undefined;
}

export function useHeaderActions({
  route: { client, sid, onBack, onOpenSession, searchTarget },
  conversation: {
    session, setSession, turns, setRefusedDraft, isArchived, setUnarchiveError, archiveRevisionRef,
  },
  sessionNotices: { setError, sessionExport, surfaceRef },
  turnState: { loading },
  readStatus: { isActive },
  artifacts: { setArtifactsOpen, setPromptAuditSid, devGateway, setLinkedAttachmentId },
  completionState: { refreshSlashCommands },
  responseSettings: { setSettingsOpen },
  appPicker: { refreshAppLaunchers },
  transcriptJump: { revealTranscriptHit, jumpToTurn },
  headerModel: { isSubagent },
}: Pick<SessionParts,
  'route' | 'conversation' | 'sessionNotices' | 'turnState' | 'readStatus' | 'artifacts' |
  'completionState' | 'responseSettings' | 'appPicker' | 'transcriptJump' | 'headerModel'
>) {
  // The export formats hang under `anchor`: the header menu gives its own control. The key and
  // the palette use the header, or the top of the pane.
  const askExport = (anchor?: AnchorBox, onBack?: () => void) => {
    const surface = surfaceRef.current?.getBoundingClientRect();
    const header = surfaceRef.current?.querySelector('[data-session-header]')?.getBoundingClientRect();
    const top = surface && { top: surface.top, bottom: surface.top, right: surface.right };
    sessionExport.open(client, { id: sid, title: session?.title?.trim() ?? '' }, anchor ?? header ?? top ?? null, onBack);
  };
  // A session without turns has nothing to export.
  const canExport = turns.length > 0;
  const revealSearchTarget = useEffectEvent((hit: TranscriptSearchTarget) => void revealTranscriptHit(hit));
  const shownSearchTarget = useRef<TranscriptSearchTarget | undefined>(undefined);
  useEffect(() => {
    if (!isActive || loading || !searchTarget || shownSearchTarget.current === searchTarget) return;
    shownSearchTarget.current = searchTarget;
    revealSearchTarget(searchTarget);
  }, [isActive, loading, searchTarget]);
  const spaces = useSessionSpaces(client, sid, session, setSession, isArchived || isSubagent, onBack, setError);
  const headerCommands: SessionHeaderCommands = {
    goals: () => client.sessionGoals(sid),
    jumpToGoalTurn: (id) => jumpToTurn(id, 0),
    goalExcerpt: (id) => {
      const turn = turns.find(row => row.turn_id === id);
      const block = turn?.content?.slice().reverse().find(item => item.type === 'prose');
      return block && goalNote(block.markdown);
    },
    spaces,
    exportSession: canExport ? askExport : undefined,
    onMenuOpen: () => { refreshSlashCommands(); void refreshAppLaunchers(); },
    promptAudit: devGateway ? () => setPromptAuditSid(sid) : undefined,
    settings: () => setSettingsOpen(true),
    // The verbs of the session row, in the title menu too. Each gateway answer is the new row.
    pin: session && !isSubagent ? {
      isPinned: isFavorite(session),
      toggle: () => void client.setSessionFavorite(sid, !isFavorite(session)).then(setSession, (cause: Error) => setError(cause.message)),
    } : undefined,
    rename: isSubagent ? undefined : (next: string) =>
      void client.renameSession(sid, next).then(setSession, (cause: Error) => setError(cause.message)),
    fork: canExport && !isSubagent ? () =>
      void client.forkSession(sid).then((forked) => onOpenSession(forked.id, true), (cause: Error) => setError(cause.message)) : undefined,
    archive: session && !isSubagent ? {
      isArchived,
      toggle: () => void client.setSessionArchived(sid, !isArchived).then((row) => {
        archiveRevisionRef.current += 1;
        setRefusedDraft(null);
        setUnarchiveError(null);
        setSession(row);
      }, (cause: Error) => setError(cause.message)),
    } : undefined,
    remove: isSubagent ? undefined : () => {
      removeInBackground(client.base, [sid], (id) => client.deleteSession(id), session?.title);
      onBack();
    },
    toggleArtifacts: () => {
      setLinkedAttachmentId(null);
      setArtifactsOpen((was) => !was);
    },
  };

  return { askExport, canExport, headerCommands };
}

export function useSessionShortcuts({
  route: { sid, onOpenSession, onOpenParent, onManageProviders },
  conversation: { session },
  readStatus: { isActive },
  responseSettings: { setSettingsOpen },
  transcriptFollow: { scrollToEnd },
  voiceCapabilities: { voiceSupported },
  voiceCapture: { toggleVoice },
  sessionTeam: { agents },
  appViews: { panelViews, setSideTab, setPanelChoice },
  appPicker: { setAppsAsked, menuApps, setPickedAppId, pickedApp, openApp },
  reviewPanel: { isPanelOpen, selectedTab },
  handsFreeVoice: { switchVoiceMode },
  headerModel: { isSubagent },
  headerActions: { askExport, canExport },
}: Pick<SessionParts,
  'route' | 'conversation' | 'readStatus' | 'responseSettings' | 'transcriptFollow' |
  'voiceCapabilities' | 'voiceCapture' | 'sessionTeam' | 'appViews' | 'appPicker' | 'reviewPanel' |
  'handsFreeVoice' | 'headerModel' | 'headerActions'
>) {
  const togglePanel = () => {
    if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
    setPanelChoice(!isPanelOpen);
  };
  const closeApp = () => setPickedAppId(null);
  // The command toggles the only app. With more apps it asks the menu.
  const askApps = () => {
    const only = menuApps.length === 1 ? menuApps[0] : undefined;
    if (only) {
      if (only.id === pickedApp?.view.id) closeApp();
      else openApp(only.id);
    }
    else setAppsAsked((count) => count + 1);
  };
  // The C-x keys and the command palette run the same actions as the controls above.
  const parentId = isSubagent ? session?.agent?.parent_id : undefined;
  useCommands({
    recenter: () => scrollToEnd('smooth'),
    'live-panel': panelViews.length > 0 && (() => { setSideTab('live'); setPickedAppId(null); setPanelChoice(!(isPanelOpen && selectedTab === 'live')); }),
    'session-apps': menuApps.length > 0 && askApps,
    providers: onManageProviders && (() => onManageProviders()),
    'toggle-voice-recording': voiceSupported && (() => void toggleVoice()),
    'toggle-voice-conversation': voiceSupported && (() => void switchVoiceMode()),
    'session-settings': () => setSettingsOpen(true),
    'export-session': canExport && (() => askExport()),
    'agent-parent': !!parentId && (() => onOpenSession(parentId)),
  });
  // ← opens the leader, → the subagent that works, else the newest one.
  const hopTeam = useEffectEvent((event: KeyboardEvent) => {
    if (event.defaultPrevented || event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
    if (arrowsTaken(event.target)) return;
    const target = agentHop(event.key, sid, parentId, agents);
    if (!target) return;
    event.preventDefault();
    if (target === parentId) (onOpenParent ?? onOpenSession)(target);
    else onOpenSession(target);
  });
  useEffect(() => {
    if (!isActive) return;
    window.addEventListener('keydown', hopTeam);
    return () => window.removeEventListener('keydown', hopTeam);
  }, [isActive]);

  return { togglePanel, closeApp };
}
