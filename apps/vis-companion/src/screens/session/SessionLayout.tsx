import { BrowserComposer } from '../../lib/browser-composer';
import { TeamView } from '../../components/team-view';
import { ExportChoices } from '../../components/SessionExportMenu';
import { BrowserSession, BrowserDock } from '../../components/BrowserSession';
import { useMemo, useState, type ReactNode } from 'react';
import { AppRevealContext, SessionAppViewsContext, SessionAppsReadContext } from '../../components/app-view';
import { BackgroundTasks } from '../../components/BackgroundTasks';
import { ProviderSettingsContext } from '../../components/chat-content';
import { FileFinder } from '../../components/FileFinder';
import { useVisitState } from '../../lib/review-memory';
import { nextActiveFile, withOpenFile, type OpenFile } from '../../lib/open-files';
import { FilePanel } from '../../components/FilePanel';
import { HumanInputPrompt } from '../../components/HumanInputPrompt';
import { LivePanel } from '../../components/LivePanel';
import { PasteEditor } from '../../components/PasteEditor';
import { PromptAudit } from '../../components/PromptAudit';
import { SessionAppSlot } from '../../components/SessionAppSlot';
import { SessionHeader } from '../../components/SessionHeader';
import { SessionReview } from '../../components/SessionReview';
import { SessionSidebar } from '../../components/SessionSidebar';
import { CodeCommentsContext } from '../../components/code-comments';
import { SlashCatalog } from '../../components/slash-catalog';
import { ArtifactLinkContext } from '../../lib/artifact-links';
import { AttachImageContext } from '../../lib/attach-image';
import { DraftVoiceContext } from '../../lib/draft-voice';
import { livePlacement } from '../../lib/live-view';
import { OpenPathContext, ReviewPathContext } from '../../lib/open-path';
import { OpenSessionContext, SessionLinksContext } from '../../lib/open-session';
import { SessionRootsContext } from '../../lib/session-roots';
import { PreviewSession, VisualizationPrompt } from '../../lib/visualization-prompt';
import { ProviderRouterDialog } from '../RouterScreen';
import { ScopedSettingsScreen } from '../settings/ScopedSettingsScreen';
import { SessionFooter } from './SessionFooter';
import { TranscriptPane } from './TranscriptPane';
import type { SessionViewModel } from './model';

function WorkspaceFiles({ model, id }: { model: SessionViewModel; id: string }) {
  const { client, sid } = model.route;
  const { fileComments, addFileComment, dropFileComment, promptFileComments } = model.sessionFiles;
  const { panelKey } = model.appViews;
  const [files, setFiles] = useVisitState<OpenFile[]>(panelKey + id + ':files', []);
  const [active, select] = useVisitState<string | null>(panelKey + id + ':active', null);
  return <>
    <FileFinder client={client} sid={sid} instance={id} hasFiles={files.length > 0}
      onOpen={path => {
        setFiles(current => withOpenFile(current, { path }));
        select(path);
      }} />
    {files.length > 0 && <div className="min-h-0 flex-1">
      <FilePanel client={client} sid={sid} files={files} active={active} onSelect={select}
        onCloseFile={path => {
          select(nextActiveFile(files, path, active));
          setFiles(files.filter(file => file.path !== path));
        }}
        onClose={() => setFiles([])} comments={fileComments} onAddComment={addFileComment}
        onDropComment={dropFileComment} onPrompt={promptFileComments} />
    </div>}
  </>;
}

function SessionPanels({ model }: { model: SessionViewModel }) {
  const { client, subscriptions, sid } = model.route;
  const { session } = model.conversation;
  const { surfaceRef } = model.sessionNotices;
  const { isActive } = model.readStatus;
  const { artifactsOpen } = model.artifacts;
  const { sessionLiveViews } = model.sessionSurfaces;
  const { panelViews, docksPanel, panelKey, setSideTab, setPanelChoice, backgroundPanel, setBackgroundPanel } =
    model.appViews;
  const { setPickedAppId, pickedApp } = model.appPicker;
  const { reviewAvailable, isPanelOpen, selectedTab, reviewTarget } = model.reviewPanel;
  const {
    openFiles,
    setOpenFiles,
    activeFile,
    setActiveFile,
    openPath,
    closeFile,
    fileComments,
    addFileComment,
    dropFileComment,
    promptFileComments,
    promptReviewComments,
  } = model.sessionFiles;
  const { isSubagent } = model.headerModel;
  const { closeApp } = model.sessionShortcuts;

  const transport = useMemo(() => !client.isMember && !isSubagent && client.browser ? client.browser(sid) : null,
    [client, isSubagent, sid]);
  const [taskPane, setTaskPane] = useState<HTMLDivElement | null>(null);
  const rightPanel = (processes: ReactNode) => (
    <SessionSidebar
      key={JSON.stringify([panelKey, session?.root])}
      spaceIds={session?.space_ids}
      under={docksPanel ? undefined : surfaceRef}
      client={client}
      sid={sid}
      selected={selectedTab}
      processes={processes && <div className="contents" ref={setTaskPane}>{processes}</div>}
      onSelect={(id) => {
        setSideTab(id);
        setPanelChoice(true);
      }}
      onClose={() => setPanelChoice(false)}
      onOpen={openPath}
      fileGroup={id => <WorkspaceFiles key={id} id={id} model={model} />}
      files={
        openFiles.length > 0 ? (
          <FilePanel
            client={client}
            sid={sid}
            files={openFiles}
            active={activeFile}
            onSelect={setActiveFile}
            onCloseFile={closeFile}
            onClose={() => setOpenFiles([])}
            comments={fileComments}
            onAddComment={addFileComment}
            onDropComment={dropFileComment}
            onPrompt={promptFileComments}
          />
        ) : null
      }
      review={reviewAvailable ? (
        <SessionReview key={sid} client={client} sid={sid} target={reviewTarget}
          lastSettledTurnId={model.turnState.lastSettledTurnId} onPrompt={promptReviewComments} />
      ) : null}
      live={
        panelViews.length ? (
          <LivePanel
            key={backgroundPanel?.press}
            initialViewId={backgroundPanel?.id}
            views={panelViews}
            client={client}
            sid={sid}
            onClose={() => setPanelChoice(false)}
          />
        ) : null
      }
    />
  );
  return (
    <BrowserSession key={JSON.stringify([panelKey, sid])} visible={isPanelOpen} transport={transport} running={model.turnState.running}
      executing={model.turnState.runningTurn?.progress?.kind === 'code'}
      reveal={() => {
        if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
        setSideTab('browser');
        setPanelChoice(true);
      }}>
      {pickedApp?.slot === 'sidebar' && (
        <SessionAppSlot client={client} sid={sid} view={pickedApp.view} slot="sidebar" onClose={closeApp} />
      )}
      <BackgroundTasks
        key={JSON.stringify([client.base, sid])}
        client={client}
        subscriptions={subscriptions}
        sid={sid}
        views={sessionLiveViews}
        enabled={!client.isMember && !!subscriptions && isActive && !artifactsOpen && !isSubagent}
        open={isPanelOpen && (taskPane !== null || selectedTab === 'processes')}
        onClose={() => setPanelChoice(false)}
        onOpen={() => {
          if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
          setSideTab('processes');
          setPanelChoice(true);
        }}
        onOpenView={(view) => {
          if (livePlacement(view) === 'panel') {
            if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
            setSideTab('live');
            setBackgroundPanel((held) => ({ id: view.id, press: (held?.press ?? 0) + 1 }));
            setPanelChoice(true);
          } else {
            const target = surfaceRef.current?.querySelector<HTMLElement>(
              `[data-live-view-id="${CSS.escape(view.id)}"]`,
            );
            target?.scrollIntoView({ block: 'nearest' });
            target?.focus({ preventScroll: true });
          }
        }}
      >
        {(processes) => <BrowserDock visible={isPanelOpen} panelKey={panelKey} docked={docksPanel}>
          {rightPanel(processes)}
        </BrowserDock>}
      </BackgroundTasks>
    </BrowserSession>
  );
}

function SessionTopBar({ model }: { model: SessionViewModel }) {
  const { client, subscriptions, sid, navigation, onManageProviders } = model.route;
  const { sessionExport } = model.sessionNotices;
  const { modelPref, commitModelPref, routerOpen, routerAnchor, closeRouter } = model.modelPreferences;
  const { promptAuditSid, setPromptAuditSid } = model.artifacts;
  const { editingPaste } = model.draftAttachments;
  const { settingsTarget, settingsOpen, setSettingsOpen, reasoningBusy, chooseReasoning, defaultPref } = model.responseSettings;
  const { reasoningPick, reasoningLevel } = model.modelOptions;
  const { closePasteEditor, savePasteEdit } = model.composerPayload;
  const { pickerKnobs } = model.pickerKnobs;
  const { appsAsked, menuApps, pickedApp, openApp } = model.appPicker;
  const { isPanelOpen } = model.reviewPanel;
  const { headerModel } = model.headerModel;
  const { headerCommands } = model.headerActions;
  const { togglePanel, closeApp } = model.sessionShortcuts;

  return (
    <>
      {/* A run BLOCKED on the operator (`vis.request_human_input`) parks until it
       is answered. Its overlay stands in THIS pane, so a waiting question
       never covers the desk beside it — the TUI shows the same form. */}
      <HumanInputPrompt client={client} subscriptions={subscriptions} sid={sid} withSessionOpen />
      {sessionExport.menu && <ExportChoices {...sessionExport.menu} />}
      {settingsOpen && (
        <ScopedSettingsScreen
          client={client}
          target={{ ...settingsTarget, label: headerModel.title }}
          onClose={() => setSettingsOpen(false)}
        />
      )}
      {promptAuditSid === sid && <PromptAudit client={client} sid={sid} onClose={() => setPromptAuditSid(null)} />}
      <SessionHeader
        navigation={navigation}
        model={headerModel}
        commands={headerCommands}
        sentAttachments={client.isSignedIn ? client : undefined}
        panel={client.isMember ? undefined : { isOpen: isPanelOpen, onToggle: togglePanel }}
        apps={
          menuApps.length > 0
            ? {
                items: menuApps,
                openId: pickedApp?.view.id ?? null,
                onPick: openApp,
                onClose: closeApp,
                asked: appsAsked,
              }
            : undefined
        }
      />
      {pickedApp?.slot === 'sheet' && (
        <SessionAppSlot client={client} sid={sid} view={pickedApp.view} slot="sheet" onClose={closeApp} />
      )}
      {routerOpen && (
        <ProviderRouterDialog
          client={client}
          sid={sid}
          onClose={closeRouter}
          // The model the footer names: the pick of the session, or the default it runs on.
          pin={modelPref?.model ? modelPref : defaultPref}
          onPicked={commitModelPref}
          onManageProvider={client.isMember ? undefined : onManageProviders}
          anchor={routerAnchor}
          knobs={pickerKnobs}
          reasoning={
            reasoningPick
              ? {
                  label: reasoningPick.setting.label,
                  value: reasoningLevel,
                  choices: reasoningPick.choices,
                  busy: reasoningBusy,
                  choose: (value: string) => chooseReasoning(reasoningPick.setting, value),
                }
              : undefined
          }
        />
      )}

      {editingPaste && (
        <PasteEditor key={editingPaste.id} paste={editingPaste} onDismiss={closePasteEditor} onSave={savePasteEdit} />
      )}
    </>
  );
}

export function SessionLayout({ model }: { model: SessionViewModel }) {
  const { client, onOpenSession, onManageProviders } = model.route;
  const { previewSession, isArchived } = model.conversation;
  const { surfaceRef } = model.sessionNotices;
  const { artifactLinks } = model.artifacts;
  const { slashCommands } = model.completionState;
  const { sessionAppViews, isAppsRead } = model.sessionSurfaces;
  const { attachCapturedImage } = model.composerPayload;
  const { revealApp } = model.appPicker;
  const { reviewAvailable, openReviewPath } = model.reviewPanel;
  const { sessionRoots, openPath, codeComments, promptDesign } = model.sessionFiles;
  const { isSubagent } = model.headerModel;

  const [hiddenBy, hide] = useState<string | null>(null);
  const composer = useMemo(() => isSubagent || isArchived ? null : { hiddenBy, hide }, [hiddenBy, isSubagent, isArchived]);
  const screen = (
    <AttachImageContext.Provider value={attachCapturedImage}>
      <SessionAppViewsContext.Provider value={sessionAppViews}>
        <SessionAppsReadContext.Provider value={isAppsRead}>
          <AppRevealContext.Provider value={revealApp}>
            <SessionRootsContext.Provider value={sessionRoots}>
              <div className="relative flex h-full min-h-0 w-full">
                <section
                  // Every layer that belongs to THIS session — an opened run, the paste editor —
                  // stands in here, so it covers the pane and never the desk beside it. The pane
                  // has no entry fade: every switch remounts it, and a fade from blank is a flicker.
                  data-session-surface
                  ref={surfaceRef}
                  // A hover note, such as the task of an agent, stays in this pane below its header.
                  data-hover-note-bounds
                  className={`relative flex h-full min-h-0 min-w-0 flex-1 flex-col overflow-hidden bg-ink`}
                >
                  <SessionTopBar model={model} />

                  <TeamView.Provider value="mix">
                    <TranscriptPane model={model} />
                    <SessionFooter model={model} hideComposer={!!composer?.hiddenBy && model.reviewPanel.isPanelOpen} />
                  </TeamView.Provider>
                </section>
                <BrowserComposer.Provider value={composer}><SessionPanels model={model} /></BrowserComposer.Provider>
              </div>
            </SessionRootsContext.Provider>
          </AppRevealContext.Provider>
        </SessionAppsReadContext.Provider>
      </SessionAppViewsContext.Provider>
    </AttachImageContext.Provider>
  );
  return (
    <OpenPathContext.Provider value={openPath}>
      <OpenSessionContext.Provider value={onOpenSession}>
        <ArtifactLinkContext.Provider value={artifactLinks}>
          <CodeCommentsContext.Provider value={codeComments}>
            <ProviderSettingsContext.Provider value={onManageProviders}>
              <ReviewPathContext value={reviewAvailable ? openReviewPath : null}>
                <SessionLinksContext.Provider value={client}>
                  <VisualizationPrompt.Provider value={isArchived || isSubagent ? null : promptDesign}>
                    <PreviewSession.Provider value={previewSession}>
                      <DraftVoiceContext.Provider value={previewSession}>
                        <SlashCatalog.Provider value={slashCommands}>{screen}</SlashCatalog.Provider>
                      </DraftVoiceContext.Provider>
                    </PreviewSession.Provider>
                  </VisualizationPrompt.Provider>
                </SessionLinksContext.Provider>
              </ReviewPathContext>
            </ProviderSettingsContext.Provider>
          </CodeCommentsContext.Provider>
        </ArtifactLinkContext.Provider>
      </OpenSessionContext.Provider>
    </OpenPathContext.Provider>
  );
}
