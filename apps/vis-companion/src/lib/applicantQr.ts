// Only the 80 ASCII bytes of a return code. QR version 5-M has two
// blocks of 43 data bytes and 24 Reed-Solomon check bytes each.
const size = 37;
const block = 43;
const checks = 24;

function multiply(a: number, b: number) {
  let value = 0;
  for (; b; b >>>= 1) {
    if (b & 1) value ^= a;
    a = (a << 1) ^ (a & 128 ? 0x11d : 0);
  }
  return value;
}

function parity(bytes: number[]) {
  let divisor = [1];
  for (let i = 0, root = 1; i < checks; i++, root = multiply(root, 2)) {
    const next = [...divisor, 0];
    divisor.forEach((v, j) => { next[j + 1] ^= multiply(v, root); });
    divisor = next;
  }
  const work = [...bytes, ...Array<number>(checks).fill(0)];
  for (let i = 0; i < block; i++) {
    const factor = work[i];
    divisor.forEach((v, j) => { work[i + j] ^= multiply(v, factor); });
  }
  return work.slice(block);
}

function codewords(code: string) {
  // Byte mode (0100), eight-bit length, payload and four terminator bits.
  const data = [0x40 | (code.length >> 4)];
  let carry = code.length << 4;
  for (const char of code) {
    const byte = char.charCodeAt(0);
    data.push((carry & 255) | (byte >> 4));
    carry = byte << 4;
  }
  data.push(carry & 255, 0xec, 0x11, 0xec, 0x11);
  const left = data.slice(0, block);
  const right = data.slice(block);
  const interleave = (a: number[], b: number[]) => a.flatMap((v, i) => [v, b[i]]);
  return [...interleave(left, right), ...interleave(parity(left), parity(right))];
}

// SVG path in a 45 × 45 viewBox, including the four-module quiet zone.
export function applicantPath(code: string): string | null {
  if (!/^vis:\/\/applicant#[a-f0-9]{64}$/.test(code)) return null;
  const cells = new Int8Array(size * size).fill(-1);
  function put(x: number, y: number, dark: boolean) {
    if (x >= 0 && y >= 0 && x < size && y < size) cells[y * size + x] = Number(dark);
  }
  for (let i = 0; i < size; i++) {
    put(i, 6, i % 2 === 0);
    put(6, i, i % 2 === 0);
  }
  function square(cx: number, cy: number, radius: number) {
    for (let y = -radius; y <= radius; y++) {
      for (let x = -radius; x <= radius; x++) {
        const distance = Math.max(Math.abs(x), Math.abs(y));
        put(cx + x, cy + y, radius === 4 ? distance !== 4 && distance !== 2 : distance !== 1);
      }
    }
  }
  square(3, 3, 4);
  square(33, 3, 4);
  square(3, 33, 4);
  square(30, 30, 2);
  // Format word for M, mask 0. Skip both timing lines.
  for (let i = 0; i < 15; i++) {
    const dark = Boolean(0x5412 & (1 << i));
    if (i < 8) put(8, i < 6 ? i : i + 1, dark);
    else put(i === 8 ? 7 : 14 - i, 8, dark);
    if (i < 8) put(36 - i, 8, dark);
    else put(8, 22 + i, dark);
  }
  put(8, 29, true);
  const words = codewords(code);
  let bit = 0;
  let up = true;
  for (let right = size - 1; right > 0; right -= 2) {
    if (right === 6) right--;
    for (let row = 0; row < size; row++) {
      const y = up ? size - row - 1 : row;
      for (const x of [right, right - 1]) {
        if (cells[y * size + x] !== -1) continue;
        const byte = words[bit >> 3] ?? 0; // seven remainder bits
        const dark = Boolean(byte & (128 >> (bit % 8)));
        put(x, y, dark !== ((x + y) % 2 === 0));
        bit++;
      }
    }
    up = !up;
  }
  let path = '';
  cells.forEach((v, i) => {
    if (v === 1) path += `M${4 + i % size} ${4 + Math.floor(i / size)}h1v1h-1z`;
  });
  return path;
}
