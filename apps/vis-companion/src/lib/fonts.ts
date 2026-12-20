function pair(value: string, text: string, code: string) {
  return { value, text, code, label: `${text} + ${code}` };
}

export const FONT_PAIRS = [
  pair('dm-sans', 'DM Sans', 'DM Mono'),
  pair('schibsted-grotesk', 'Schibsted Grotesk', 'Geist Mono'),
  pair('manrope', 'Manrope', 'JetBrains Mono'),
  pair('rubik', 'Rubik', 'Fira Code'),
  pair('nunito', 'Nunito', 'IBM Plex Mono'),
];
