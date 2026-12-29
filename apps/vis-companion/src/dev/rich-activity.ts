import copyCases from '../../../../contract/fixtures/activity-copy.json';
import { activityProjectionFromWire } from '../lib/activity';
import { liveViewFromWire } from '../lib/live-view';

const sample = copyCases.find(({ name }) => name === 'shared components in a test presentation')!;
const receipt = activityProjectionFromWire(sample.projection)!.rows[0].presentation!;
const testEvidence = receipt.sections![0];
const lintSample = copyCases.find(({ name }) => name === 'shared code marks in a lint finding')!;
const lintEvidence = activityProjectionFromWire(lintSample.projection)!.rows[0].presentation!.sections![0];

export const SHARED_DETAIL_PROJECTION = sample.projection;
export const SHARED_CODE_PROJECTION = lintSample.projection;
export const SHARED_DETAIL_VIEW = liveViewFromWire({
  id: 'shared-components',
  title: 'Shared components',
  nodes: [...receipt.content, ...testEvidence.content, ...lintEvidence.content].map((block, index) => ({
    ...block, id: `result-${index}`,
  })),
})!;
