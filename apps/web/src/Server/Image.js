import sharp from "sharp";

export function resizeSampleImpl() {
  return sharp({
    create: {
      width: 64,
      height: 64,
      channels: 4,
      background: { r: 154, g: 52, b: 18, alpha: 1 },
    },
  })
    .resize(32, 32)
    .webp()
    .toBuffer({ resolveWithObject: true })
    .then(({ info }) => ({
      width: info.width,
      height: info.height,
      format: info.format,
      byteLength: info.size,
      sharpVersion: sharp.versions.sharp,
    }));
}
