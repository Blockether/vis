import { SearchTrigger } from '@/components/SearchInput/SearchInput';

/**
 * THE ONE SEARCH, at the top of the list beside New session. It opens the search
 * dialog, which lists the open session's hits first.
 */
export function SearchRow({ onPress }: { onPress: (() => void) | null }) {
  return <SearchTrigger label="Search sessions" onPress={onPress} />;
}
