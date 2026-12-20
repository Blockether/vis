import type { FileSuggestion, SlashCommand } from '../lib/types';

type FileSuggestions = {
  kind: 'files';
  items: readonly FileSuggestion[];
  selectedIndex: number;
  onSelect: (file: FileSuggestion) => void;
};

type SlashSuggestions = {
  kind: 'slashes';
  items: readonly SlashCommand[];
  selectedIndex: number;
  onSelect: (command: SlashCommand) => void;
};

export type ComposerSuggestionsProps = FileSuggestions | SlashSuggestions;

export function composerSuggestionListId(kind: ComposerSuggestionsProps['kind']): string {
  return kind === 'files' ? 'file-mention-list' : 'slash-command-list';
}
