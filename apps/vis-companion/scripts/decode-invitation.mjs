export async function decode(page, modules) {
  return page.evaluate(bits => {
    const width = Math.sqrt(bits.length);
    if (!Number.isInteger(width)) throw new Error('Invalid QR matrix');
    const scale = 5;
    const side = (width + 8) * scale;
    const canvas = document.createElement('canvas');
    canvas.width = canvas.height = side;
    const ctx = canvas.getContext('2d');
    ctx.fillStyle = 'white';
    ctx.fillRect(0, 0, side, side);
    ctx.fillStyle = 'black';
    bits.forEach((dark, i) => {
      if (dark) ctx.fillRect((4 + i % width) * scale, (4 + Math.floor(i / width)) * scale, scale, scale);
    });
    const image = ctx.getImageData(0, 0, side, side);
    const decoded = window.jsQR(image.data, side, side);
    if (!decoded) throw new Error('Unreadable QR');
    return decoded.data;
  }, modules);
}
