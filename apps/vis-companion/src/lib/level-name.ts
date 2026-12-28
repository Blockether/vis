/** The word for a thinking level. `quick` is the saved value; people read it as light. */
export function levelName(level: string): string {
  return level === 'quick' ? 'light' : level;
}
