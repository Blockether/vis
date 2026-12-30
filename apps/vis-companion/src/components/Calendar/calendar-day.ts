export const pad = (value: number) => String(value).padStart(2, '0');

/** The day of epoch ms on the clock of this device. */
export function localDay(millis: number): string {
  const date = new Date(millis);
  return `${date.getFullYear()}-${pad(date.getMonth() + 1)}-${pad(date.getDate())}`;
}
