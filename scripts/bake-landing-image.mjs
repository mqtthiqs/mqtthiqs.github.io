/**
 * Bakes the landing page pine-duotone & film-grain SVG filter pipeline
 * from src/assets/images/background.jpg -> src/assets/images/background-pine.jpg.
 *
 * Equivalent SVG filters (sRGB):
 *   #mineral-duotone:
 *     feColorMatrix  type="saturate" values="0.5"
 *     feComponentTransfer  gamma amplitude="1.15" exponent="0.78" offset="-0.02"
 *     feComponentTransfer  table
 *       R: 0.095 0.34  0.945
 *       G: 0.140 0.42  0.940
 *       B: 0.110 0.36  0.915
 *     feColorMatrix  type="saturate" values="0.6"
 *
 *   #film-grain (overlay, opacity: 0.4):
 *     feTurbulence   type="fractalNoise" baseFrequency="0.9" numOctaves="2"
 *     feColorMatrix  type="saturate" values="0"
 *     feComponentTransfer  linear slope="2.2" intercept="-0.6", A discrete="1"
 *
 * Usage: node scripts/bake-landing-image.mjs
 */

import sharp from 'sharp';

const INPUT_PATH = 'src/assets/images/background.jpg';
const OUTPUT_PATH = 'src/assets/images/background-pine.jpg';

const PARAMS = {
  preSaturate: 0.5,
  gamma: { amplitude: 1.15, exponent: 0.78, offset: -0.02 },
  table: {
    r: [0.095, 0.34, 0.945],
    g: [0.14, 0.42, 0.94],
    b: [0.11, 0.36, 0.915],
  },
  postSaturate: 0.6,
  grain: {
    // Matches CSS baseFrequency="0.9" numOctaves="2" at ~800-1200px display width
    cellPx: 3.0,
    slope: 2.2,
    intercept: -0.6,
    opacity: 0.4,
    seed: 0x51a7f3c9,
  },
};

const clamp01 = (v) => (v < 0 ? 0 : v > 1 ? 1 : v);

function saturate(r, g, b, s) {
  const lum = 0.213 * r + 0.715 * g + 0.072 * b;
  return [
    clamp01(lum + (r - lum) * s),
    clamp01(lum + (g - lum) * s),
    clamp01(lum + (b - lum) * s),
  ];
}

function tableLookup(c, [v0, v1, v2]) {
  if (c <= 0) return v0;
  if (c >= 1) return v2;
  if (c < 0.5) return v0 + c * 2 * (v1 - v0);
  return v1 + (c - 0.5) * 2 * (v2 - v1);
}

function overlay(base, blend) {
  return base < 0.5 ? 2 * base * blend : 1 - 2 * (1 - base) * (1 - blend);
}

// Deterministic mulberry32 PRNG + bilinear 2-octave fractal value noise
function createNoiseSampler(width, height, cellPx, seed) {
  let state = seed | 0;
  const rand = () => {
    state = (state + 0x6d2b79f5) | 0;
    let t = Math.imul(state ^ (state >>> 15), 1 | state);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };

  function makeOctave(step) {
    const gw = Math.ceil(width / step) + 2;
    const gh = Math.ceil(height / step) + 2;
    const grid = new Float32Array(gw * gh);
    for (let i = 0; i < grid.length; i++) grid[i] = rand();
    return {
      step,
      gw,
      sample(x, y) {
        const fx = x / step;
        const fy = y / step;
        const x0 = fx | 0;
        const y0 = fy | 0;
        const tx = fx - x0;
        const ty = fy - y0;
        const i00 = y0 * gw + x0;
        const top = grid[i00] + (grid[i00 + 1] - grid[i00]) * tx;
        const bot = grid[i00 + gw] + (grid[i00 + gw + 1] - grid[i00 + gw]) * tx;
        return top + (bot - top) * ty;
      },
    };
  }

  const oct1 = makeOctave(cellPx);
  const oct2 = makeOctave(cellPx * 0.5);

  return (x, y) => (oct1.sample(x, y) * 2 + oct2.sample(x, y)) / 3;
}

const { data, info } = await sharp(INPUT_PATH)
  .removeAlpha()
  .raw()
  .toBuffer({ resolveWithObject: true });

const { width, height, channels } = info;
const out = Buffer.allocUnsafe(width * height * 3);
const sampleNoise = createNoiseSampler(width, height, PARAMS.grain.cellPx, PARAMS.grain.seed);

const { amplitude, exponent, offset } = PARAMS.gamma;
const { slope, intercept, opacity } = PARAMS.grain;

for (let y = 0; y < height; y++) {
  for (let x = 0; x < width; x++) {
    const idx = (y * width + x) * channels;
    let r = data[idx] / 255;
    let g = data[idx + 1] / 255;
    let b = data[idx + 2] / 255;

    // 1. Pre-desaturate
    [r, g, b] = saturate(r, g, b, PARAMS.preSaturate);

    // 2. Gamma transfer
    r = clamp01(amplitude * Math.pow(r, exponent) + offset);
    g = clamp01(amplitude * Math.pow(g, exponent) + offset);
    b = clamp01(amplitude * Math.pow(b, exponent) + offset);

    // 3. 3-stop pine duotone table
    r = tableLookup(r, PARAMS.table.r);
    g = tableLookup(g, PARAMS.table.g);
    b = tableLookup(b, PARAMS.table.b);

    // 4. Post-saturate master tint
    [r, g, b] = saturate(r, g, b, PARAMS.postSaturate);

    // 5. Monochrome fractal grain (overlay)
    const n = clamp01(sampleNoise(x, y) * slope + intercept);
    r = r * (1 - opacity) + overlay(r, n) * opacity;
    g = g * (1 - opacity) + overlay(g, n) * opacity;
    b = b * (1 - opacity) + overlay(b, n) * opacity;

    const oIdx = (y * width + x) * 3;
    out[oIdx] = Math.round(clamp01(r) * 255);
    out[oIdx + 1] = Math.round(clamp01(g) * 255);
    out[oIdx + 2] = Math.round(clamp01(b) * 255);
  }
}

await sharp(out, { raw: { width, height, channels: 3 } })
  .jpeg({ quality: 92, mozjpeg: true })
  .toFile(OUTPUT_PATH);

console.log(`Baked ${OUTPUT_PATH} (${width}x${height})`);
