import { readFileSync, writeFileSync } from 'node:fs';

const schema = new URL('../../../contract/schema/gateway.json', import.meta.url);
const output = new URL('../src/lib/gateway-vocabulary.generated.ts', import.meta.url);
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
  GOAL_STATUSES: defs.session_goal.properties.status.oneOf.map(({ const: status, title }) => ({ status, title })),
  MCP_APP_PROTOCOL: defs.mcp_app_envelope.properties.protocol_version.const,
  MCP_APP_SERVER_METHODS: defs.mcp_app_rpc.properties.method.enum,
  BRAND_PROPERTIES: defs.web_brand.properties,
  BRAND_HREF: defs.web_brand_href,
  BRAND_LINK_PROPERTIES: defs.web_brand_link.properties,
  BRAND_THEME_PROPERTIES: defs.web_brand_theme.properties,
};

const source = [
  '// Generated from gateway.json. Run npm run gen:gateway-vocabulary to update.',
  ...Object.entries(constants).map(([name, value]) => `export const ${name} = ${JSON.stringify(value, null, 2)} as const;`),
  '',
].join('\n');

if (process.argv.includes('--check')) {
  if (readFileSync(output, 'utf8') !== source) {
    console.error('Gateway vocabulary is out of date. Run npm run gen:gateway-vocabulary.');
    process.exitCode = 1;
  }
} else {
  writeFileSync(output, source);
}
