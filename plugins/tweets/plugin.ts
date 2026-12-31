import { definePlugin } from '../sdk/plugin.ts';
import { isAction, isInvocation, isRequest, isState, manifest, maxDrafts,
  type TweetsAction, type TweetsRequest, type TweetsState } from './contract.ts';

function reduce({ revision, drafts }: TweetsState, action: TweetsAction): TweetsState {
  const next = revision + 1;
  const version = String(next);
  if (action.kind === 'add') {
    if (drafts.length >= maxDrafts) throw Error('Remove a draft to make room.');
    return { revision: next, drafts: [{ id: version, version, text: action.text }, ...drafts] };
  }
  const current = drafts.find(draft => draft.id === action.id);
  if (!current) throw Error('This draft was removed.');
  if (current.version !== action.version) throw Error('This draft changed. Review the latest version first.');
  const rest = drafts.filter(draft => draft.id !== action.id);
  if (action.kind === 'edit') rest.unshift({ id: current.id, version, text: action.text });
  return { revision: next, drafts: rest };
}

export const plugin = definePlugin({
  manifest, isAction, isRequest, isInvocation, isState, reduce,
  initial: (): TweetsState => ({ revision: 0, drafts: [] }),
  worker: (state: TweetsState, request: TweetsRequest) => request.kind === 'read' ? state : reduce(state, request),
});
export default plugin;
