export function matchesEngineModel(model: string, search: string) {
  const words = (value: string) => value.toLowerCase().replace(/[-_]+/g, ' ').trim();
  const needle = words(search);
  return !search || (Boolean(needle) && words(model).includes(needle));
}
