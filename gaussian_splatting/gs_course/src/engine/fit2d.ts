import type { Vec3 } from './math.ts'
import { createImage, type Image } from './image.ts'
import { Adam, gaussianRandom, logit, mseLoss, sigmoid } from './optim.ts'
import { rasterize, rasterizeBackward, type Raster, type Splat, type SplatGrad } from './raster.ts'

export const STRIDE = 9

export const MX = 0

export const MY = 1

export const LSX = 2

export const LSY = 3

export const ANGLE = 4

export const RED = 5

export const OPACITY = 8

export type Blobs = { count: number; params: Float64Array; depth: Float64Array }

export function initBlobs(count: number, width: number, height: number, rng: () => number): Blobs {
  const params = new Float64Array(count * STRIDE)
  const depth = new Float64Array(count)
  const size = Math.sqrt((width * height) / count) / 2
  for (let i = 0; i < count; i++) {
    const row = params.subarray(i * STRIDE, (i + 1) * STRIDE)
    row.set([rng() * width, rng() * height, Math.log(size), Math.log(size), rng() * Math.PI, 0.5, 0.5, 0.5, logit(0.5)])
    depth[i] = rng()
  }
  return { count, params, depth }
}

export function toSplats(blobs: Blobs): Splat[] {
  const splats: Splat[] = []
  for (let i = 0; i < blobs.count; i++) {
    const r = blobs.params.subarray(i * STRIDE, (i + 1) * STRIDE)
    const sx = Math.exp(r[LSX])
    const sy = Math.exp(r[LSY])
    const u = 1 / (sx * sx)
    const v = 1 / (sy * sy)
    const cos = Math.cos(r[ANGLE])
    const sin = Math.sin(r[ANGLE])
    splats.push({
      mean: [r[MX], r[MY]],
      conic: [u * cos * cos + v * sin * sin, (u - v) * sin * cos, u * sin * sin + v * cos * cos],
      radius: 3 * Math.max(sx, sy),
      color: [r[RED], r[RED + 1], r[RED + 2]],
      opacity: sigmoid(r[OPACITY]),
      depth: blobs.depth[i],
    })
  }
  return splats
}

export function paramGrads(blobs: Blobs, splatGrads: SplatGrad[]): Float64Array {
  const out = new Float64Array(blobs.count * STRIDE)
  for (let i = 0; i < blobs.count; i++) {
    const r = blobs.params.subarray(i * STRIDE, (i + 1) * STRIDE)
    const g = splatGrads[i]
    const u = Math.exp(-2 * r[LSX])
    const v = Math.exp(-2 * r[LSY])
    const cos = Math.cos(r[ANGLE])
    const sin = Math.sin(r[ANGLE])
    const [dA, dB, dC] = g.conic
    const du = dA * cos * cos + dB * sin * cos + dC * sin * sin
    const dv = dA * sin * sin - dB * sin * cos + dC * cos * cos
    const o = sigmoid(r[OPACITY])
    out.set([
      g.mean[0],
      g.mean[1],
      du * -2 * u,
      dv * -2 * v,
      dA * -2 * (u - v) * sin * cos + dB * (u - v) * (cos * cos - sin * sin) + dC * 2 * (u - v) * sin * cos,
      g.color[0],
      g.color[1],
      g.color[2],
      g.opacity * o * (1 - o),
    ], i * STRIDE)
  }
  return out
}

export const LEARNING_RATES = [0.2, 0.2, 0.01, 0.01, 0.02, 0.01, 0.01, 0.01, 0.05]

export function forwardBackward(blobs: Blobs, target: Image, background: Vec3) {
  const splats = toSplats(blobs)
  const raster: Raster = rasterize(splats, target.width, target.height, background)
  const { loss, grad } = mseLoss(raster.image, target)
  const splatGrads = rasterizeBackward(splats, raster, background, grad)
  return { loss, image: raster.image, splatGrads, grads: paramGrads(blobs, splatGrads) }
}

export function sampleTarget(width: number, height: number): Image {
  const image = createImage(width, height)
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) {
      const t = y / height
      let color: Vec3 = [0.2 + 0.8 * t, 0.4 + 0.3 * t, 0.9 - 0.6 * t]
      if (Math.hypot(x - width * 0.68, y - height * 0.35) < width * 0.13) color = [1, 0.85, 0.2]
      if (y > height * 0.7 + 4 * Math.sin(x / 6)) color = [0.15, 0.45, 0.2]
      if (Math.abs(x - y * 0.5 - width * 0.1) < 2 && y > height * 0.4) color = [0.35, 0.2, 0.1]
      image.data.set(color, (y * width + x) * 3)
    }
  }
  return image
}

export type DensifyStats = { gradSum: Float64Array; seen: Float64Array }

export function newStats(count: number): DensifyStats {
  return { gradSum: new Float64Array(count), seen: new Float64Array(count) }
}

export function trackStats(stats: DensifyStats, splatGrads: SplatGrad[]): void {
  splatGrads.forEach((g, i) => {
    const norm = Math.hypot(g.mean[0], g.mean[1])
    if (norm > 0) {
      stats.gradSum[i] += norm
      stats.seen[i] += 1
    }
  })
}

export type DensifyOptions = { gradThreshold: number; sizeThreshold: number; minOpacity: number; maxCount: number }

export function densify(
  blobs: Blobs,
  adam: Adam,
  stats: DensifyStats,
  options: DensifyOptions,
  rng: () => number,
): { blobs: Blobs; adam: Adam } {
  const rows: { source: number; params: Float64Array; depth: number; fresh: boolean }[] = []
  const copy = (i: number) => blobs.params.slice(i * STRIDE, (i + 1) * STRIDE)
  for (let i = 0; i < blobs.count; i++) {
    const row = copy(i)
    if (sigmoid(row[OPACITY]) < options.minOpacity) continue
    const average = stats.seen[i] > 0 ? stats.gradSum[i] / stats.seen[i] : 0
    const room = rows.length + (blobs.count - i) < options.maxCount
    if (average <= options.gradThreshold || !room) {
      rows.push({ source: i, params: row, depth: blobs.depth[i], fresh: false })
      continue
    }
    const sx = Math.exp(row[LSX])
    const sy = Math.exp(row[LSY])
    if (Math.max(sx, sy) < options.sizeThreshold) {
      rows.push({ source: i, params: row, depth: blobs.depth[i], fresh: false })
      rows.push({ source: i, params: copy(i), depth: rng(), fresh: true })
      continue
    }
    const cos = Math.cos(row[ANGLE])
    const sin = Math.sin(row[ANGLE])
    for (let k = 0; k < 2; k++) {
      const child = copy(i)
      const zx = gaussianRandom(rng) * sx
      const zy = gaussianRandom(rng) * sy
      child[MX] += cos * zx - sin * zy
      child[MY] += sin * zx + cos * zy
      child[LSX] -= Math.log(1.6)
      child[LSY] -= Math.log(1.6)
      rows.push({ source: i, params: child, depth: rng(), fresh: true })
    }
  }
  const params = new Float64Array(rows.length * STRIDE)
  const depth = new Float64Array(rows.length)
  const next = new Adam(rows.length * STRIDE)
  next.t = adam.t
  rows.forEach((row, j) => {
    params.set(row.params, j * STRIDE)
    depth[j] = row.depth
    if (!row.fresh) {
      next.m.set(adam.m.subarray(row.source * STRIDE, (row.source + 1) * STRIDE), j * STRIDE)
      next.v.set(adam.v.subarray(row.source * STRIDE, (row.source + 1) * STRIDE), j * STRIDE)
    }
  })
  return { blobs: { count: rows.length, params, depth }, adam: next }
}
