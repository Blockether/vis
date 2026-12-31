// Emit selections in display order, independent of click order.
export function updateSelection(options: readonly { value: string }[], selected: ReadonlySet<string>, key: string, checked: boolean) {
  return options.map(option => option.value).filter(value => value === key ? checked : selected.has(value));
}
