import { readFileSync, writeFileSync } from 'node:fs';

const schema = new URL('../../../contract/schema/gateway.json', import.meta.url);
const { $defs: defs } = JSON.parse(readFileSync(schema, 'utf8'));

// Ship the words and bounds the browser reads, not the gateway's API docs.
const constants = {
  GATEWAY_PROTOCOL: defs.handshake.properties.protocol.const,
  MIN_GATEWAY_PROTOCOL: defs.handshake.properties.min_gateway.const,
  SPEECH_JOB_EVENT: defs.job_event_type.oneOf.find((type) => type['x-vis-direction'] === 'synthesize')?.const ?? 'speech.job',
  TURN_TERMINAL_EVENTS: defs.session_event_type.oneOf.filter((type) => type['x-vis-turn-terminal']).map((type) => type.const),
  TURN_STREAM_EVENTS: defs.session_event_type.oneOf.filter((type) => type['x-vis-turn-stream']).map((type) => type.const),
  TURN_EXECUTION_TERMINAL: defs.turn_execution_terminal_status.enum,
  TURN_SETTLED: defs.turn_settled_status.oneOf.flatMap((status) => status.enum ?? []),
  GOAL_HISTORY_LIMIT: defs.session_goal.properties.history.maxItems,
  GOAL_REASONS: defs.goal_transition.properties.reason.enum,
  GOAL_ACTORS: defs.goal_transition.properties.actor.enum,
  GOAL_OBJECTIVE_LIMIT: defs.session_goal.properties.objective.maxLength,
  GOAL_STATUSES: defs.goal_status.oneOf.map(({ const: status, title }) => ({ status, title })),
  MCP_APP_PROTOCOL: defs.mcp_app_envelope.properties.protocol_version.const,
  MCP_APP_SERVER_METHODS: defs.mcp_app_rpc.properties.method.enum,
  BRAND_PROPERTIES: defs.web_brand.properties,
  BRAND_HREF: defs.web_brand_href,
  BRAND_LINK_PROPERTIES: defs.web_brand_link.properties,
  BRAND_THEME_PROPERTIES: defs.web_brand_theme.properties,
};

const note = '// Generated from gateway.json. Run npm run gen:gateway-vocabulary to update.';
const outputs = {
  '../src/lib/gateway-vocabulary.generated.ts': [
    note,
    ...Object.entries(constants).map(([name, value]) => `export const ${name} = ${JSON.stringify(value, null, 2)} as const;`),
    '',
  ],
  // The Shortcuts of iOS wait for a turn outside the web view.
  '../native/shortcuts/Sources/VisShortcutsCore/VisVocabulary.swift': [
    note,
    '',
    '/// The turn statuses that end a wait, as in the SDK\'s `Turn.wait`.',
    'public let visSettledStatuses: Set<String> = [',
    ...[...constants.TURN_EXECUTION_TERMINAL, ...constants.TURN_SETTLED].map((status) => `  ${JSON.stringify(status)},`),
    ']',
    '',
  ],
};

for (const [path, lines] of Object.entries(outputs)) {
  const output = new URL(path, import.meta.url);
  const source = lines.join('\n');
  if (!process.argv.includes('--check')) {
    writeFileSync(output, source);
  } else if (readFileSync(output, 'utf8') !== source) {
    console.error(`${path} is out of date. Run npm run gen:gateway-vocabulary.`);
    process.exitCode = 1;
  }
}
