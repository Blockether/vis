import councilWake from '../../../../contract/fixtures/council-wake.json';
import { describe, expect, it } from 'vitest';

import { pasteSummary } from './paste';
import {
  answerExcerpt,
  outlineEntry,
  outlineStatus,
  promptLabel,
  transcriptRows,
} from './transcript-outline';

/** A paste as the composer sends it: a fence with its summary, then its content. */
const pasted = (content: string) =>
  ['````vis-paste', pasteSummary('aaaaaaaaaaaa', content), content, '````'].join('\n');

describe('promptLabel', () => {
  it('cuts the image tokens of the composer out of the words', () => {
    expect(promptLabel('[IMAGE:aaaaaaaaaaaa] cut this token')).toBe('cut this token');
    expect(promptLabel('look [IMAGE:bbbbbbbbbbbb] at [IMAGE:cccccccccccc] this')).toBe('look at this');
  });

  it('drops image captions and image paths', () => {
    const image = '````vis-image\n[Image: shot.png]\n/tmp/vis/shot.png\n````\nfix this';
    expect(promptLabel(image)).toBe('fix this');
    expect(promptLabel('compare /tmp/shots/a.png with this')).toBe('compare with this');
  });

  it('reads a short paste as its words and a long paste as its summary', () => {
    expect(promptLabel(`see this\n${pasted('a\nb\nc')}\nand fix it`)).toBe('see this a b c and fix it');
    const log = Array.from({ length: 60 }, (_, line) => `line ${line} of the log`).join('\n');
    expect(promptLabel(`${pasted(log)}\nwhy does this fail?`)).toBe(`${pasteSummary('aaaaaaaaaaaa', log).replace(':aaaaaaaaaaaa', '')} why does this fail?`);
  });

  it('names a prompt without words by what it holds', () => {
    expect(promptLabel('[IMAGE:aaaaaaaaaaaa]')).toBe('Attachments only');
    expect(promptLabel('', 2)).toBe('Attachments only');
    expect(promptLabel('')).toBe('Empty message');
  });
});

describe('answerExcerpt', () => {
  it('keeps the words of Markdown and drops its marks', () => {
    expect(
      answerExcerpt('## Plan\n\n**Bold** and *italic* with `code` and [a link](https://x.y).'),
    ).toBe('Plan Bold and italic with code and a link.');
    expect(answerExcerpt('![chart](a.png) see <https://x.y> and ~~old~~ new')).toBe(
      'chart see https://x.y and old new',
    );
  });

  it('drops code blocks, also one that the cut left open', () => {
    expect(answerExcerpt('Before\n```clj\n(+ 1 2)\n```\nAfter')).toBe('Before After');
    expect(answerExcerpt('Start\n~~~\nopen code')).toBe('Start');
  });

  it.each([
    ['- one\n- [x] two\n> quoted\n1. three\n* four', 'one two quoted three four'],
    ['| a | b |\n|---|:--:|\n| 1 | 2 |', 'a b 1 2'],
    ['One\n\n---\n\nTwo\n***', 'One Two'],
  ])('extracts the answer from %j', (input, expected) => {
    expect(answerExcerpt(input)).toBe(expected);
  });

  it('keeps stars and underscores that are not emphasis', () => {
    expect(answerExcerpt('a * b * c and snake_case_name')).toBe('a * b * c and snake_case_name');
    expect(answerExcerpt('Use \\*stars\\* here')).toBe('Use *stars* here');
  });

  it('cuts a long answer with an ellipsis', () => {
    const excerpt = answerExcerpt('word '.repeat(81));
    expect(excerpt).toHaveLength(400);
    expect(excerpt.endsWith('…')).toBe(true);
    expect(answerExcerpt('')).toBe('');
  });
});

describe('outlineEntry', () => {
  it('reads the answer and the state of a transcript row', () => {
    expect(
      outlineEntry({
        turn_id: 't1',
        request: '[IMAGE:aaaaaaaaaaaa] why?',
        attachments: [{}],
        status: 'done',
        content: [
          { id: '1', type: 'tool', tool: 'read', status: 'completed' },
          { id: '2', type: 'prose', markdown: '**Because** it is.' },
          { id: '3', type: 'speech', text: 'Because it is.' },
        ],
      }),
    ).toEqual({ id: 't1', label: 'why?', answer: 'Because it is. Because it is.', status: 'done', isCouncil: false });
  });

  it('reads the answer and the state of a fork point from the gateway', () => {
    expect(
      outlineEntry({ turn_id: 't2', request: 'hi', request_kind: 'council', answer: '## Yes\n\nIt is.', status: 'failed' }),
    ).toEqual({ id: 't2', label: 'hi', answer: 'Yes It is.', status: 'failed', isCouncil: true });
  });

  it('uses the wire note for a Council turn, and the entry when there is no note', () => {
    for (const turn of councilWake.turns) {
      expect(outlineEntry({ ...turn, request_kind: 'council' })).toMatchObject({
        label: turn.council.note ?? turn.council.content,
        isCouncil: true,
      });
    }
  });

  it('names a turn that a fork settled as forked, not as cancelled', () => {
    const settled = { turn_id: 't3', request: 'go on', status: 'interrupted', prior_outcome: 'cancelled' };
    const notice = { id: 'n', type: 'notice', code: 'turn_forked', message: 'Forked from this point.' } as const;
    expect(outlineEntry({ ...settled, content: [notice] }).status).toBe('forked');
    expect(outlineEntry({ turn_id: 't3', request: 'go on', status: 'cancelled', is_forked: true }).status).toBe('forked');
    expect(outlineEntry({ ...settled, content: [] }).status).toBe('cancelled');
  });
});

describe('outlineStatus', () => {
  it('names each wire status of a turn', () => {
    const wire = ['completed', 'streaming', 'running', 'queued', 'pending', 'suspended'];
    const ended = ['cancelled', 'interrupted', 'failed', 'error'];
    expect([...wire, ...ended].map((status) => outlineStatus(status))).toEqual([
      'done',
      'running',
      'running',
      'queued',
      'queued',
      'waiting',
      'cancelled',
      'interrupted',
      'failed',
      'failed',
    ]);
  });

  it('names each durable status that the transcript sends', () => {
    expect(['done', 'running', 'error', 'interrupted'].map((status) => outlineStatus(status))).toEqual([
      'done',
      'running',
      'failed',
      'interrupted',
    ]);
  });

  it('gives no state for a missing or unknown status', () => {
    expect(outlineStatus()).toBeNull();
    expect(outlineStatus('sent')).toBeNull();
    expect(outlineStatus('unknown')).toBeNull();
    expect(outlineStatus('constructor')).toBeNull();
  });

  it('marks a settled turn that ended in a cancel as cancelled, as the transcript does', () => {
    expect(outlineStatus('completed', 'cancelled')).toBe('cancelled');
    expect(outlineStatus(undefined, 'cancelled')).toBe('cancelled');
    expect(outlineStatus('streaming', 'cancelled')).toBe('running');
  });
});

describe('transcriptRows', () => {
  it('reads the turns of the column and of its chunks, in order', () => {
    const row = (id: string) => ({ dataset: { turnId: id } }) as unknown as HTMLElement;
    const chunk = (...turns: HTMLElement[]) => ({ dataset: { turnChunk: '' }, children: turns }) as unknown as HTMLElement;
    const other = { dataset: {} } as unknown as HTMLElement;
    const column = { children: [other, chunk(row('a'), row('b')), chunk(row('c')), row('d')] } as unknown as HTMLElement;
    expect(transcriptRows(column).map((turn) => turn.dataset.turnId)).toEqual(['a', 'b', 'c', 'd']);
  });
});

// Regression: typed hands-free replies remain searchable in the transcript outline.
describe('typed presentation outline', () => {
  it('includes conversation and visual text but not silence metadata', () => {
    const entry = outlineEntry({ turn_id: 'typed', content: [
      { id: 'c', type: 'conversation', phase: 'answer', text: 'The result is ready.' },
      { id: 'v', type: 'visual', markdown: '**Verification passed.**' },
      { id: 's', type: 'silence', reason: 'user_requested' },
    ] });
    expect(entry.answer).toContain('The result is ready.');
    expect(entry.answer).toContain('Verification passed.');
    expect(entry.answer).not.toContain('user_requested');
  });
});
