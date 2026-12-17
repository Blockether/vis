import { describe, expect, it } from 'vitest';

import gatewaySchema from '../../../../contract/schema/gateway.json';
import {
  auditedLabel,
  day,
  decisionsAbout,
  PROMPT_AUDIT_AUDIENCES,
  PROMPT_AUDIT_VERDICTS,
  filterParts,
  groupParts,
  openDecisions,
  ownerKind,
  pickVariant,
  sendIds,
  statusTally,
  type PromptAuditDecision,
  type PromptAuditPart,
  type PromptAuditState,
  type PromptAuditVariant,
} from './prompt-audit';

const def = (name: string) => gatewaySchema.$defs[name as keyof typeof gatewaySchema.$defs] as {
  required?: string[];
  properties?: Record<string, unknown>;
  enum?: string[];
};

/**
 * The row speaks the schema: it carries every field that the gateway always sends, and no
 * field that the schema does not name (it refuses extra ones).
 */
function expectShape(name: string, row: object) {
  const schema = def(name);
  expect(Object.keys(row)).toEqual(expect.arrayContaining(schema.required ?? []));
  expect(Object.keys(row).filter((key) => !(key in (schema.properties ?? {})))).toEqual([]);
}

function part(overrides: Partial<PromptAuditPart> = {}): PromptAuditPart {
  return {
    key: 'vis | Rules',
    message: 'system',
    owner: 'vis',
    label: 'Rules',
    tokens: 100,
    chars: 400,
    digest: 'd1',
    content: 'The rules.',
    status: 'same',
    ...overrides,
  };
}

function decision(overrides: Partial<PromptAuditDecision> = {}): PromptAuditDecision {
  return {
    id: 'd-1',
    at: 1,
    by: 'human',
    key: 'vis | Rules',
    variant: 'orca/leader/interactive',
    digest: 'd1',
    verdict: 'rewrite',
    note: 'shorter',
    resolved: null,
    stale: false,
    ...overrides,
  };
}

function variant(overrides: Partial<PromptAuditVariant> = {}): PromptAuditVariant {
  return {
    variant: 'orca/leader/interactive',
    runtime: 'orca',
    audience: 'leader',
    interactive: true,
    tokens: 100,
    chars: 400,
    digest: 'v1',
    token_source: 'estimate',
    baseline_at: null,
    by_owner: [],
    parts: [],
    removed: [],
    ...overrides,
  };
}

describe('owner families', () => {
  it('reads the family before the colon and calls an unknown one other', () => {
    expect(ownerKind('vis')).toBe('vis');
    expect(ownerKind('runtime:orca')).toBe('runtime');
    expect(ownerKind('project')).toBe('project');
    expect(ownerKind('tool')).toBe('other');
  });
});

describe('part groups', () => {
  it('joins the neighbouring parts of one message and owner into one section', () => {
    const groups = groupParts([
      part({ key: 'vis | A', tokens: 10 }),
      part({ key: 'vis | B', tokens: 5 }),
      part({ key: 'runtime:orca | C', owner: 'runtime:orca', tokens: 7 }),
      part({ key: 'vis | D', tokens: 3 }),
    ]);
    expect(groups.map((group) => group.parts.map((row) => row.key))).toEqual([
      ['vis | A', 'vis | B'],
      ['runtime:orca | C'],
      ['vis | D'],
    ]);
    expect(groups[0].tokens).toBe(15);
  });
});

describe('filters', () => {
  const parts = [
    part({ key: 'vis | Rules', status: 'changed' }),
    part({ key: 'runtime:orca | Tools', owner: 'runtime:orca', label: 'Tools', status: 'new' }),
  ];

  it('keeps the parts of one status', () => {
    expect(filterParts(parts, { status: 'new', text: '' }).map((row) => row.key)).toEqual([
      'runtime:orca | Tools',
    ]);
  });

  it('matches the text against the label, the owner and the key', () => {
    expect(filterParts(parts, { status: 'all', text: 'orc' }).map((row) => row.key)).toEqual([
      'runtime:orca | Tools',
    ]);
    expect(filterParts(parts, { status: 'all', text: 'rule' }).map((row) => row.key)).toEqual([
      'vis | Rules',
    ]);
  });

  it('tallies the status of every part', () => {
    expect(statusTally(parts)).toEqual({ new: 1, changed: 1, same: 0 });
  });
});

describe('variants', () => {
  it('picks the runtime and role, and falls back to the first variant', () => {
    const variants = [variant(), variant({ variant: 'orca/subagent/cli', audience: 'subagent' })];
    expect(pickVariant(variants, 'orca', 'subagent')?.audience).toBe('subagent');
    expect(pickVariant(variants, 'node', 'leader')?.variant).toBe('orca/leader/interactive');
  });

  it('names the baseline of a variant that nobody audited yet', () => {
    expect(auditedLabel(variant())).toBe('not audited');
    expect(auditedLabel(variant({ baseline_at: 1_700_000_000_000 }))).toContain('2023');
  });
});

describe('decisions', () => {
  const decisions = [
    decision({ id: 'open-1' }),
    decision({ id: 'closed-1', resolved: 'done in abc1234' }),
    decision({ id: 'open-2', key: 'vis | Other' }),
  ];

  it('keeps only the decisions that still wait', () => {
    expect(openDecisions(decisions).map((row) => row.id)).toEqual(['open-1', 'open-2']);
  });

  it('reads the open decisions of one part', () => {
    expect(decisionsAbout(decisions, 'vis | Rules', 'orca/leader/interactive').map((row) => row.id)).toEqual([
      'open-1',
    ]);
  });

  it('sends every open decision, or only the chosen ones', () => {
    expect(sendIds(decisions, new Set())).toEqual(['open-1', 'open-2']);
    expect(sendIds(decisions, new Set(['open-2']))).toEqual(['open-2']);
  });
});

describe('the gateway schema', () => {
  it('offers the verdicts and the roles that this module speaks', () => {
    expect(def('prompt_audit_verdict').enum).toEqual([...PROMPT_AUDIT_VERDICTS]);
    expect(def('prompt_audit_variant').properties?.audience).toEqual({
      type: 'string',
      enum: [...PROMPT_AUDIT_AUDIENCES],
    });
  });

  it('sends the state, its variants, parts and decisions as this module types them', () => {
    const state: PromptAuditState = {
      root: '/project',
      verdicts: [...PROMPT_AUDIT_VERDICTS],
      variants: [variant()],
      decisions: [decision()],
      open: 1,
      auditor: null,
    };
    expectShape('prompt_audit', state);
    expectShape('prompt_audit_variant', variant());
    expectShape('prompt_audit_part', part());
    expectShape('prompt_audit_decision', decision());
    expectShape('prompt_audit_owner', { owner: 'vis', tokens: 1 });
  });
});

describe('ledger dates', () => {
  // The gateway writes Unix seconds, the format that the extension wrote before it.
  it('reads a decision time as seconds', () => {
    expect(day(1_700_000_000)).toBe('14/11/2023');
  });

  it('reads the accepted baseline as seconds', () => {
    expect(auditedLabel(variant({ baseline_at: 1_700_000_000_000 }))).toBe('audited 14/11/2023');
  });

  it('would land in the year 58917 if it read the time as milliseconds', () => {
    expect(day(1_797_101_858_695)).toContain('58917');
  });
});
