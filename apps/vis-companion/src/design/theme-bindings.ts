import type { ThemeProperty } from '../../../../plugins/sdk/theme.generated';

/** Shared views use their own utility classes, a child control or the text style of their caller. */
type SharedBinding =
  | { kind: 'direct' }
  | { kind: 'child'; component: string }
  | { kind: 'inherited'; variables: readonly [ThemeProperty, ...ThemeProperty[]] };

const direct = { kind: 'direct' } as const;
const prose = ['--text-body', '--leading-body', '--palette-fg'] as const;
export const sharedBindings = new Map<string, SharedBinding>([
  ['AppBandMenu', direct],
  ['AppLogPanel', direct],
  ['Calendar', direct],
  ['CommandSurface', direct],
  ['DiffBlock', direct],
  ['DraftEditor', direct],
  ['EmptyPane', direct],
  ['ErrorBoundary', direct],
  ['FormLabel', { kind: 'child', component: 'Text' }],
  ['IconText', { kind: 'inherited', variables: prose }],
  ['JustifiedProse', { kind: 'inherited', variables: prose }],
  ['LinkedText', direct],
  ['LiveText', { kind: 'inherited', variables: [...prose, '--text-ui', '--leading-ui', '--palette-ai-bubble-fg'] }],
  ['LiveVoiceDock', direct],
  ['LoadingSession', direct],
  ['Markdown', direct],
  ['MermaidBlock', direct],
  ['NoticeToast', { kind: 'child', component: 'Toast' }],
  ['PanelLoading', { kind: 'child', component: 'Skeleton' }],
  ['PerfOverlay', direct],
  ['PluginInstaller', direct],
  ['PluginPermissions', direct],
  ['ProgressMeter', direct],
  ['ResizeEdge', direct],
  ['Sheet', { kind: 'child', component: 'Dialog' }],
  ['ShellView', direct],
  ['SyntaxCodeBlock', direct],
  ['TranscriptDetails', direct],
]);
