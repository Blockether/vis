export const initialCrop = { turns: 0, horizontal: false, vertical: false, ratio: 0 };
export type CropOptions = typeof initialCrop;

// A vertical reflection is a half turn followed by a horizontal reflection.
export function cropTransform({ turns, horizontal, vertical }: CropOptions) {
  return { turns: (turns + (vertical ? 2 : 0)) % 4, flipped: horizontal !== vertical };
}
