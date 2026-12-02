export default {
  supplyChain: { enabled: false },
  ignore: {
    files: [
      'dist*/**', 'android/**', 'ios/**', 'native/**', 'storybook-static/**',
      'coverage/**', 'build/**', 'target/**', 'graphify-out/**',
      'scripts/**', 'src/dev/**', 'src/**/*.test.*', 'src/**/*.stories.*',
    ],
    overrides: [
      // The gateway supplies the authorization URL. Vis checks its redirect and state.
      { files: ['src/lib/oauth.ts'], rules: ['react-doctor/url-prefilled-privileged-action'] },
      // FormLabel wraps each textarea in a visible label.
      { files: ['src/screens/settings/MachineSettings.tsx'], rules: ['react-doctor/no-placeholder-only-field'] },
      // These hooks remove the listeners or cancel the timer or animation in cleanup.
      {
        files: ['src/components/TranscriptOutline.tsx', 'src/lib/fit-rows.ts', 'src/lib/clamp-motion.ts'],
        rules: ['react-doctor/effect-needs-cleanup'],
      },
      // The ref callback disconnects the observer when React clears the node.
      { files: ['src/components/DataTable.tsx'], rules: ['react-doctor/effect-needs-cleanup'] },
      // This cache revokes the object URLs when it evicts their entries.
      { files: ['src/lib/gateway.ts'], rules: ['react-doctor/no-create-object-url-without-revoke'] },
      // A person presses Play before the app mounts either player.
      { files: ['src/components/CanvasItem.tsx'], rules: ['react-doctor/no-autoplay-without-muted'] },
      // These effects release the observer, listener, or timer in cleanup.
      {
        files: ['src/components/ChatContent.tsx', 'src/components/LiveCanvas.tsx', 'src/lib/session-drag.ts', 'src/screens/SessionScreen.tsx', 'src/screens/TranscriptExport.tsx'],
        rules: ['react-doctor/effect-needs-cleanup'],
      },
      // Cleanup removes a native subscription even if registration finishes late.
      { files: ['src/App.tsx'], rules: ['react-doctor/effect-needs-cleanup'] },
      // The viewport driver cancels its scheduled work and removes its listeners.
      { files: ['src/lib/viewport.ts'], rules: ['react-doctor/effect-needs-cleanup'] },
      // The click guard ends after the pointer-up click, even when the drag effect has stopped.
      { files: ['src/components/AppNodes.tsx'], rules: ['react-doctor/effect-needs-cleanup'] },
      // These reads check for cancellation before they change state.
      {
        files: ['src/components/ActivityPanel.tsx', 'src/components/LiveView.tsx', 'src/screens/sessions/SessionSearchScopes.tsx', 'src/screens/settings/ScopedSettingsDialog.tsx', 'src/screens/SessionScreen.tsx'],
        rules: ['react-doctor/no-set-state-after-await-in-effect'],
      },
      // The send and save handlers catch request failures and show them in the UI.
      { files: ['src/components/LiveBoard.tsx', 'src/screens/settings/MachineSettings.tsx'], rules: ['react-doctor/no-floating-then-in-jsx-handler'] },
      // The history key identifies the pages to read. A new copy of the same pages needs no read.
      { files: ['src/components/ActivityPanel.tsx'], rules: ['react-doctor/exhaustive-deps'] },
      // The signature changes when the content changes. It is the key for layout work.
      { files: ['src/components/JustifiedProse.tsx'], rules: ['react-doctor/exhaustive-deps'] },
      // This effect drops rows that already started and stops when the queue has none.
      { files: ['src/screens/SessionScreen.tsx'], rules: ['react-doctor/no-self-updating-effect'] },
      // The updater edits its own copy, not the previous state.
      { files: ['src/screens/SessionsScreen.tsx'], rules: ['react-doctor/no-side-effect-in-state-updater-function'] },
      // A new entry starts open. The person controls it after mount.
      { files: ['src/screens/settings/SettingField.tsx'], rules: ['react-doctor/no-derived-useState'] },
      // HumanInputFieldLabel supplies the label text. The OTP input handles keyboard input.
      { files: ['src/components/HumanInputPrompt.tsx'], rules: ['react-doctor/label-has-associated-control', 'react-doctor/no-static-element-interactions'] },
      // Empty calendar cells are spacers, not controls.
      { files: ['src/components/Calendar.tsx'], rules: ['react-doctor/control-has-associated-label'] },
      // The grid handles keyboard navigation. Cells are not separate tab stops.
      { files: ['src/components/DataTable.tsx'], rules: ['react-doctor/click-events-have-key-events'] },
      // These capture handlers do not activate controls. Child controls handle the keyboard.
      {
        files: ['src/components/LiveBoard.tsx', 'src/components/SwipeActions.tsx', 'src/screens/SessionScreen.tsx', 'src/screens/settings/SettingsLayout.tsx'],
        rules: ['react-doctor/click-events-have-key-events'],
      },
      // These containers handle shortcuts, pointer focus, or backdrop dismissal. The controls remain keyboard accessible.
      {
        files: ['src/components/AppAttachment.tsx', 'src/components/AppNodes.tsx', 'src/components/PasteEditor.tsx', 'src/components/ProjectFolderSheet.tsx'],
        rules: ['react-doctor/no-static-element-interactions'],
      },
      // Keep inline text in the line layout. Each opener handles both Enter and Space.
      {
        files: ['src/components/ActivityPanel.tsx', 'src/components/MarkdownArtifact.tsx', 'src/components/linked-text.tsx'],
        rules: ['react-doctor/prefer-tag-over-role'],
      },
      // Use the same meter colors and track size in all WebViews.
      { files: ['src/components/ProviderAuth.tsx'], rules: ['react-doctor/prefer-tag-over-role'] },
      // The cleanup revokes the URL that the async callback creates.
      { files: ['src/components/FilePreview.tsx', 'src/components/ZipArchive.tsx'], rules: ['react-doctor/no-create-object-url-without-revoke'] },
    ],
  },
  rules: {
    // The local refresh lint owns the export rules for shared UI modules.
    'react-doctor/only-export-components': 'off',
    // The app uses shared overlays to manage focus, touch gestures, and the back button.
    'react-doctor/prefer-html-dialog': 'off',
  },
};
