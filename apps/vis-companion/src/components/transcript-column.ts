/** Centre the new-session cue instead of the turns. */
export function transcriptColumnClass({ empty }: { empty: boolean }): string {
  return `transcript-column mx-auto min-h-full w-full max-w-3xl mouse:max-w-6xl ${
    empty ? 'flex flex-col py-(--layout-lg) sm:py-(--layout-xxl)' : 'flex flex-col justify-end pb-(--layout-lg) sm:pb-(--layout-xxl)'
  }`;
}
