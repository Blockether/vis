import { defineWorker } from 'vis-sdk-ts/plugin';
import { isAction, isInvocation } from './contract.ts';

export default defineWorker({
  isInvocation, isAction,
  async handle({ state, request }) {
    if (request.kind === 'read') return { kind: 'reply', result: state };
    return { kind: 'dispatch', action: request };
  },
});
