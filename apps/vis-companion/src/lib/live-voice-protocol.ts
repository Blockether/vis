import schema from '../../../../contract/schema/voice.json';
import { jsonObject } from './unchecked';
import type { VoiceServerEvent } from './wire.generated';

export const LIVE_VOICE_LIMITS = schema['x-vis-voice-limits'];

// Validate the portable subset used by this schema, not a second event catalog.
type Rule = {
  $ref?: string;
  oneOf?: Rule[];
  const?: unknown;
  enum?: unknown[];
  type?: string;
  properties?: Record<string, Rule>;
  required?: string[];
  additionalProperties?: boolean;
  minimum?: number;
  maximum?: number;
  maxLength?: number;
};
function valid(rule: Rule, value: unknown): boolean {
  // A shape of another file is the gateway's to check: a new key there must not end a call.
  if (rule.$ref)
    return (
      !rule.$ref.startsWith('#') ||
      valid((schema.$defs as Record<string, Rule>)[rule.$ref.split('/').at(-1)!], value)
    );
  if (rule.oneOf) return rule.oneOf.filter((part) => valid(part, value)).length === 1;
  if ('const' in rule && value !== rule.const) return false;
  if (rule.enum && !rule.enum.includes(value)) return false;
  if (rule.type === 'integer')
    return (
      Number.isInteger(value) &&
      Number(value) >= (rule.minimum ?? -Infinity) &&
      Number(value) <= (rule.maximum ?? Infinity)
    );
  if (rule.type === 'string')
    return typeof value === 'string' && value.length <= (rule.maxLength ?? Infinity);
  if (rule.type === 'boolean') return typeof value === 'boolean';
  if (rule.type === 'object') {
    const row = jsonObject(value);
    return row !== null && (
      (rule.required ?? []).every((key) => key in row) &&
      Object.entries(row).every(([key, item]) =>
        rule.properties && Object.hasOwn(rule.properties, key)
          ? valid(rule.properties[key], item)
          : rule.additionalProperties !== false,
      )
    );
  }
  return true;
}
export function parseLiveVoiceEvent(text: string): VoiceServerEvent {
  if (new TextEncoder().encode(text).length > LIVE_VOICE_LIMITS.max_control_bytes)
    throw new Error('Voice control exceeds its limit.');
  const value: unknown = JSON.parse(text);
  if (!valid(schema.$defs.server_event, value)) throw new Error('Invalid voice event.');
  return value as VoiceServerEvent;
}
export function encodeLiveVoiceControl(value: unknown): string {
  if (!valid(schema.$defs.client_control, value)) throw new Error('Invalid voice control.');
  return JSON.stringify(value);
}
export type VoiceFrame = {
  generation: number;
  streamId: number;
  sampleOffset: number;
  samples: Int16Array;
};
/** Three little-endian uint32 values, then PCM16. The direction gives the kind. */
export function encodeVoiceFrame(frame: VoiceFrame): ArrayBuffer {
  const count = frame.samples.length;
  if (count < 1 || count > LIVE_VOICE_LIMITS.frame_samples)
    throw new Error('Invalid voice frame size.');
  const buffer = new ArrayBuffer(LIVE_VOICE_LIMITS.header_bytes + count * 2);
  const view = new DataView(buffer);
  [frame.generation, frame.streamId, frame.sampleOffset].forEach((value, i) => {
    if (!Number.isInteger(value) || value < 0 || value > 0xffffffff)
      throw new Error('Invalid voice frame header.');
    view.setUint32(i * 4, value, true);
  });
  frame.samples.forEach((value, i) =>
    view.setInt16(LIVE_VOICE_LIMITS.header_bytes + i * 2, value, true),
  );
  return buffer;
}
export function decodeVoiceFrame(buffer: ArrayBuffer): VoiceFrame {
  const bytes = buffer.byteLength - LIVE_VOICE_LIMITS.header_bytes;
  if (bytes < 2 || bytes % 2 !== 0 || bytes > LIVE_VOICE_LIMITS.frame_samples * 2)
    throw new Error('Invalid voice frame size.');
  const view = new DataView(buffer);
  const samples = new Int16Array(bytes / 2);
  for (let i = 0; i < samples.length; i++)
    samples[i] = view.getInt16(LIVE_VOICE_LIMITS.header_bytes + i * 2, true);
  return {
    generation: view.getUint32(0, true),
    streamId: view.getUint32(4, true),
    sampleOffset: view.getUint32(8, true),
    samples,
  };
}
