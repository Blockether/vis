export function modelCount(count: number | undefined, failed: boolean) {
  if (failed) return 'Unavailable';
  if (count === undefined) return 'Checking…';
  return count === 1 ? '1 model' : `${count} models`;
}
