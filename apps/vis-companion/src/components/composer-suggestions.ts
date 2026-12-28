import type { SlashCommand } from '../lib/types';
import type { FileSuggestion } from '../lib/wire.generated';

type Suggestions<Kind extends string, Item> = {
  kind: Kind;
  items: readonly Item[];
  selectedIndex: number;
  onSelect: (item: Item) => void;
};

export type ComposerSuggestionsProps =
  | Suggestions<'files', FileSuggestion>
  | Suggestions<'slashes', SlashCommand>;

export function composerSuggestionListId(kind: ComposerSuggestionsProps['kind']): string {
  return kind === 'files' ? 'file-mention-list' : 'slash-command-list';
}
