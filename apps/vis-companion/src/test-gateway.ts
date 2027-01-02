import type { Session } from './lib/wire.generated';

/**
 * The routes that tests answer, by the `GatewayClient` method that calls them. This is the
 * only place in a test that spells a path. `test-gateway.test.ts` checks the public paths
 * against the contract and keeps private paths outside it.
 */
export const ROUTES = {
  plugins: 'GET /v1/plugins',
  pluginPackage: 'GET /v1/plugins/:name',
  runPlugin: 'POST /v1/plugins/actions/run',
  addProvider: 'POST /v1/providers',
  addProviderAccount: 'POST /v1/providers/:provider-id/accounts',
  addSessionToSpace: 'PUT /v1/sessions/:sid/spaces/:gid',
  archiveSessions: 'POST /v1/sessions/actions/archive',
  attachment: 'GET /v1/sessions/:sid/iterations/:iid/attachments/:idx',
  attachmentLink: 'GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/link',
  browse: 'GET /v1/fs',
  cancelAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/cancel',
  cancelCurrentTurn: 'POST /v1/sessions/:sid/cancel-current',
  cancelProviderAuth: 'POST /v1/providers/:provider-id/auth/cancel',
  cancelTurn: 'POST /v1/sessions/:sid/turns/:tid/cancel',
  capabilities: 'GET /v1/capabilities',
  clientCalls: 'GET /v1/sessions/:sid/client-calls',
  clientExtensions: 'PUT /v1/sessions/:sid/client-plugins',
  clientLease: 'POST /v1/clients',
  clientRelease: 'DELETE /v1/clients/:cid',
  clientResult: 'POST /v1/sessions/:sid/client-calls/:call_id/result',
  completeAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/complete',
  completeProviderAuth: 'POST /v1/providers/:provider-id/auth/complete',
  consumeProviderResetCredit: 'POST /v1/providers/:provider-id/reset-credits/consume',
  createDirectory: 'POST /v1/fs/actions/mkdir',
  createSession: 'POST /v1/sessions',
  createSpace: 'POST /v1/spaces',
  decisionModels: 'GET /v1/decisions/models',
  deleteProject: 'DELETE /v1/projects/:pid',
  deleteSession: 'DELETE /v1/sessions/:sid',
  deleteSpeechJob: 'DELETE /v1/speech/jobs/:job-id',
  deleteVoiceJob: 'DELETE /v1/voice/jobs/:job-id',
  devices: 'GET /v1/devices',
  editQueuedTurn: 'PATCH /v1/sessions/:sid/turns/:tid',
  endLiveVoice: 'DELETE /v1/sessions/:sid/voice/live/:vid',
  ensureProject: 'POST /v1/projects/actions/ensure',
  eventsSince: 'GET /v1/sessions/:sid/events-since',
  forgetSpeechVoice: 'DELETE /v1/speech/voices/:voice-id',
  forkSession: 'POST /v1/sessions/:sid/forks',
  health: 'GET /healthz',
  importSession: 'POST /v1/sessions/actions/import',
  importSpeechVoice: 'POST /v1/speech/voices',
  identityChat: 'POST /v1/identity/chat/:action',
  identityCouncil: 'POST /v1/identity/council',
  identityInvite: 'POST /v1/identity/invite',
  identityInviteDecide: 'POST /v1/identity/invite/decide',
  identityInviteScan: 'POST /v1/identity/invite/scan',
  identityPeople: 'POST /v1/identity/people',
  identityPersonal: 'POST /v1/identity/personal',
  identityProjects: 'POST /v1/identity/projects',
  identityProjectSessions: 'POST /v1/identity/projects/sessions',
  identitySession: 'POST /v1/identity/session',
  identityLogout: 'POST /v1/identity/logout',
  identitySigner: 'GET /v1/identity/signer',
  listProjectCatalog: 'GET /v1/projects',
  listSessions: 'GET /v1/sessions',
  listSpaces: 'GET /v1/spaces',
  liveViewLog: 'GET /v1/sessions/:sid/views/live/:view-id/log',
  liveVoiceCapabilities: 'GET /v1/voice/live/capabilities',
  startDictation: 'POST /v1/sessions/:sid/voice/dictation',
  liveVoiceSnapshot: 'GET /v1/sessions/:sid/voice/live/:vid',
  loadDecisionModel: 'POST /v1/decisions/models/:model-ref/load',
  loadSpeechModel: 'POST /v1/speech/model',
  logoutProviderAccount: 'POST /v1/providers/:provider-id/accounts/:account-id/logout',
  machineOrder: 'POST /v1/machines/order',
  markRead: 'PUT /v1/sessions/:sid/read',
  mcpAuthCancel: 'POST /v1/mcp/servers/:name/auth/cancel',
  mcpAuthComplete: 'POST /v1/mcp/servers/:name/auth/complete',
  mcpAuthPoll: 'POST /v1/mcp/servers/:name/auth/poll',
  mcpAuthStart: 'POST /v1/mcp/servers/:name/auth/start',
  mcpServers: 'GET /v1/mcp/servers',
  openPath: 'POST /v1/sessions/:sid/fs/actions/open',
  pollAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/poll',
  pollProviderAuth: 'POST /v1/providers/:provider-id/auth/poll',
  previewSetting: 'POST /v1/settings/:id/preview',
  projectsOverview: 'GET /v1/projects/overview',
  promptAudit: 'GET /v1/sessions/:sid/prompt-audit',
  promptAuditAccept: 'POST /v1/sessions/:sid/prompt-audit/accept',
  promptAuditAuditor: 'POST /v1/sessions/:sid/prompt-audit/auditor',
  promptAuditDecision: 'POST /v1/sessions/:sid/prompt-audit/decisions',
  promptAuditResolve: 'POST /v1/sessions/:sid/prompt-audit/decisions/:id/resolve',
  promptAuditSend: 'POST /v1/sessions/:sid/prompt-audit/send',
  providerAccountLimits: 'GET /v1/providers/:provider-id/accounts/:account-id/limits',
  providerLimits: 'GET /v1/providers/:provider-id/limits',
  providerPresets: 'GET /v1/provider-presets',
  providerStatus: 'GET /v1/providers/:provider-id/status',
  readPath: 'GET /v1/sessions/:sid/fs/file',
  redeemWebLaunch: 'POST /v1/web/launches/redeem',
  reloadExtensions: 'POST /v1/plugins/reload',
  removeProvider: 'DELETE /v1/providers/:provider-id',
  removeSessionFromSpace: 'DELETE /v1/sessions/:sid/spaces/:gid',
  router: 'GET /v1/router',
  searchSessions: 'GET /v1/sessions/actions/search',
  session: 'GET /v1/sessions/:sid',
  sessionAppLaunchers: 'GET /v1/sessions/:sid/views/launchers',
  sessionSnapshot: 'GET /v1/sessions/:sid/snapshot',
  sessionUsage: 'GET /v1/sessions/:sid/usage',
  setSessionModel: 'PATCH /v1/sessions/:sid/model',
  setSetting: 'POST /v1/settings',
  settings: 'GET /v1/settings',
  speak: 'POST /v1/speech',
  speakInSession: 'POST /v1/sessions/:sid/speech',
  speechJob: 'GET /v1/speech/jobs/:job-id',
  speechJobAudio: 'GET /v1/speech/jobs/:job-id/audio',
  speechJobEvents: 'GET /v1/speech/jobs/:job-id/events',
  speechModel: 'GET /v1/speech/model',
  speechVoices: 'GET /v1/speech/voices',
  startAccountAuth: 'POST /v1/providers/:provider-id/accounts/:account-id/auth/start',
  startLiveVoice: 'POST /v1/sessions/:sid/voice/live',
  startProviderAuth: 'POST /v1/providers/:provider-id/auth/start',
  status: 'GET /v1/admin/status',
  streamAttach: 'GET /v1/attach',
  submitTurn: 'POST /v1/sessions/:sid/turns',
  testDecisionModel: 'POST /v1/systemone',
  trajectory: 'GET /v1/sessions/:sid/trajectory.json',
  transcribeVoice: 'POST /v1/sessions/:sid/voice',
  transcript: 'GET /v1/sessions/:sid/transcript',
  transcriptHtml: 'GET /v1/sessions/:sid/transcript.html',
  transcriptMarkdown: 'GET /v1/sessions/:sid/transcript.md',
  transcriptSearch: 'GET /v1/sessions/:sid/transcript/search',
  turnAttachment: 'GET /v1/sessions/:sid/turns/:tid/attachments/:aid',
  turnAttachmentLink: 'GET /v1/sessions/:sid/turns/:tid/attachments/:aid/link',
  turnAttachments: 'GET /v1/sessions/:sid/turns/:tid/attachments',
  turnStatus: 'GET /v1/sessions/:sid/turns/:tid',
  turnSteps: 'GET /v1/sessions/:sid/turns/:tid/steps',
  updateAttach: 'POST /v1/attach/:stream_id',
  updateSession: 'PATCH /v1/sessions/:sid',
  updateSpace: 'PATCH /v1/spaces/:gid',
  uploadAttachment: 'POST /v1/sessions/:sid/attachments',
  viewAction: 'POST /v1/sessions/:sid/views/:view-id/actions',
  voiceJobEvents: 'GET /v1/voice/jobs/:job-id/events',
  voiceModel: 'GET /v1/voice/model',
} as const;

export type RouteName = keyof typeof ROUTES;

export interface GatewayCall {
  /** Null when `ROUTES` does not name the request. */
  route: RouteName | null;
  /** The machine that was asked, such as `http://10.0.0.5:7890`. */
  origin: string;
  /** Decoded path parameters by their contract name, such as `provider-id`. */
  params: Record<string, string>;
  query: Record<string, string>;
  headers: Headers;
  /** The parsed JSON body, the raw body such as a `Blob`, or undefined without one. */
  body: unknown;
  /** The request options as sent, such as `signal` and `redirect`. */
  init: RequestInit;
}

/** A JSON body, a whole `Response`, or a function of the call that returns either. */
type Answer = object | ((call: GatewayCall) => unknown);
export type Answers = Partial<Record<RouteName, Answer>>;

const matchers = (Object.keys(ROUTES) as RouteName[]).map((name) => {
  const [method, path] = ROUTES[name].split(' ') as [string, string];
  const names = [...path.matchAll(/:([\w-]+)/g)].map((match) => match[1]!);
  // No `^`: a gateway can be behind a path prefix.
  return { name, method, names, pattern: new RegExp(`${path.replace(/:[\w-]+/g, '([^/]+)')}$`) };
});

/** Names one request, also one that did not go through `fetch`, such as an upload. */
export function gatewayCall(input: RequestInfo | URL, init: RequestInit = {}): GatewayCall {
  const url = new URL(input instanceof Request ? input.url : String(input), globalThis.location?.origin);
  const method = init.method ?? 'GET';
  const base = {
    origin: url.origin,
    query: Object.fromEntries(url.searchParams),
    headers: new Headers(init.headers),
    body: typeof init.body === 'string' ? JSON.parse(init.body) as unknown : init.body ?? undefined,
    init,
  };
  for (const { name, method: verb, names, pattern } of matchers) {
    const found = verb === method ? pattern.exec(url.pathname) : null;
    if (!found) continue;
    const params = Object.fromEntries(names.map((key, at) => [key, decodeURIComponent(found[at + 1]!)]));
    return { ...base, route: name, params };
  }
  return { ...base, route: null, params: {} };
}

/** A JSON answer with a status, for a refusal. */
export const reply = (status: number, body: unknown = {}) => Response.json(body, { status });

/** An answer that changes with each call and then stays at the last one. */
export function inOrder(...answers: object[]) {
  let next = 0;
  return () => {
    const answer = answers[Math.min(next++, answers.length - 1)];
    return answer instanceof Response ? answer.clone() : answer;
  };
}

/** What `answers` holds for a call: a body or a `Response`, or undefined to answer as usual. */
export async function answerTo(answers: Answers | undefined, call: GatewayCall): Promise<unknown> {
  const answer = call.route === null ? undefined : answers?.[call.route];
  if (answer instanceof Response) return answer.clone();
  return await (typeof answer === 'function' ? answer(call) : answer);
}

let restore: (() => void) | undefined;
export function restoreGateway() {
  restore?.();
  restore = undefined;
}

/**
 * Puts a gateway behind `fetch` until the test ends:
 *
 *   const gateway = mockGateway({ settings: { revision: '1', groups: [] } });
 *   gateway.answer({ setSetting: ({ body }) => body, router: reply(503) });
 *   expect(gateway.to('setSetting')[0]?.body).toEqual({ id: 'sounds', enabled: true });
 *
 * A route without an answer gets 404, as from a gateway that does not have it.
 */
export function mockGateway(answers: Answers = {}) {
  let current: Answers = { ...answers };
  const calls: GatewayCall[] = [];
  const previous = globalThis.fetch;
  restore ??= () => { globalThis.fetch = previous; };
  globalThis.fetch = async (input, init) => {
    const call = gatewayCall(input, init);
    calls.push(call);
    if (call.route === null || !(call.route in current)) {
      return reply(404, { error: { type: 'not_found', message: `This test has no answer for ${call.route ?? String(input)}.` } });
    }
    const value = await answerTo(current, call);
    return value instanceof Response ? value : Response.json(value);
  };
  return {
    calls,
    /** The calls to one route, in order. */
    to: (route: RouteName) => calls.filter((call) => call.route === route),
    /** Adds answers, or replaces them. */
    answer: (more: Answers) => { current = { ...current, ...more }; },
  };
}

type SessionMatch = NonNullable<Session['match']>;
type SessionHit = SessionMatch['hits'][number];

/** Why a search row matched, as the gateway answers it. */
export function sessionMatch(
  { hits = [], ...match }: Partial<Omit<SessionMatch, 'hits'>> & { hits?: Partial<SessionHit>[] },
): SessionMatch {
  return {
    rank: 0,
    is_in_title: false,
    is_in_request: false,
    is_in_reply: false,
    is_in_thinking: false,
    request_snippet: null,
    reply_snippet: null,
    ...match,
    hits: hits.map((hit) => ({
      turn_id: 'turn',
      turn_position: 0,
      side: 'request',
      snippet: null,
      at: 0,
      request_kind: 'user',
      ...hit,
    })),
  };
}
