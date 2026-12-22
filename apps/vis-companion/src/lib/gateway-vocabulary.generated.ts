// Generated from gateway.json. Run npm run gen:gateway-vocabulary to update.
export const GATEWAY_PROTOCOL = 25 as const;
export const MIN_GATEWAY_PROTOCOL = 25 as const;
export const SPEECH_JOB_EVENT = "speech.job" as const;
export const TURN_TERMINAL_EVENTS = [
  "turn.cancelled",
  "turn.completed",
  "turn.failed"
] as const;
export const TURN_STREAM_EVENTS = [
  "block.activity",
  "block.output",
  "block.preview",
  "block.started",
  "content.block.completed",
  "content.block.delta",
  "content.block.started",
  "iteration.completed",
  "iteration.error",
  "provider.retry",
  "turn.input",
  "turn.progress"
] as const;
export const TURN_EXECUTION_TERMINAL = [
  "completed",
  "failed",
  "cancelled"
] as const;
export const TURN_SETTLED = [
  "suspended",
  "error",
  "sent"
] as const;
export const GOAL_HISTORY_LIMIT = 128 as const;
export const GOAL_REASONS = [
  "goal_set",
  "pause_command",
  "resume_command",
  "cancel_command",
  "clear_command",
  "new_message",
  "model_blocked",
  "model_complete",
  "iteration_limit",
  "turn_failed",
  "turn_cancelled"
] as const;
export const GOAL_ACTORS = [
  "user",
  "model",
  "gateway"
] as const;
export const GOAL_OBJECTIVE_LIMIT = 44000 as const;
export const GOAL_STATUSES = [
  {
    "status": "active",
    "title": "Active"
  },
  {
    "status": "paused",
    "title": "Paused"
  },
  {
    "status": "blocked",
    "title": "Blocked"
  },
  {
    "status": "budget_limited",
    "title": "Iteration limit reached"
  },
  {
    "status": "complete",
    "title": "Complete"
  },
  {
    "status": "cancelled",
    "title": "Cancelled"
  },
  {
    "status": "cleared",
    "title": "Cleared"
  }
] as const;
export const MCP_APP_PROTOCOL = "2026-01-26" as const;
export const MCP_APP_SERVER_METHODS = [
  "tools/call",
  "tools/list",
  "resources/read",
  "resources/list",
  "resources/templates/list"
] as const;
export const BRAND_PROPERTIES = {
  "name": {
    "description": "The name beside the logo and in the page title.",
    "type": "string",
    "minLength": 1,
    "maxLength": 24
  },
  "logo": {
    "description": "The picture of the brand: an `https://` address, a path of the web app, or a base64 `data:image/` URL of a PNG, JPEG, WebP or SVG picture.",
    "type": "string",
    "maxLength": 262144,
    "pattern": "^(https://|/[^/]|data:image/(png|jpeg|webp|svg\\+xml);base64,)"
  },
  "href": {
    "description": "The address that the logo opens.",
    "$ref": "#/$defs/web_brand_href"
  },
  "links": {
    "description": "The icon links of the header, in order.",
    "type": "array",
    "maxItems": 6,
    "items": {
      "$ref": "#/$defs/web_brand_link"
    }
  },
  "theme": {
    "$ref": "#/$defs/web_brand_theme"
  }
} as const;
export const BRAND_HREF = {
  "type": "string",
  "maxLength": 2048,
  "pattern": "^https?://"
} as const;
export const BRAND_LINK_PROPERTIES = {
  "icon": {
    "$ref": "view.json#/$defs/app_icon"
  },
  "label": {
    "description": "The accessible name and the tooltip of the link.",
    "type": "string",
    "minLength": 1,
    "maxLength": 40
  },
  "href": {
    "$ref": "#/$defs/web_brand_href"
  }
} as const;
export const BRAND_THEME_PROPERTIES = {
  "label": {
    "type": "string",
    "minLength": 1,
    "maxLength": 40
  },
  "base": {
    "type": "string",
    "pattern": "^[a-z0-9]+(-[a-z0-9]+)*$",
    "maxLength": 64
  },
  "colors": {
    "type": "object",
    "maxProperties": 128,
    "propertyNames": {
      "pattern": "^--[a-z0-9]+(-[a-z0-9]+)*$"
    },
    "additionalProperties": {
      "type": "string",
      "pattern": "^#[0-9a-fA-F]{6}$"
    }
  }
} as const;
