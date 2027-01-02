import type { Vec2, Vec3 } from './math.ts'
import { createImage, type Image } from './image.ts'

export type Splat = {
  mean: Vec2
  conic: Vec3
  radius: number
  color: Vec3
  opacity: number
  depth: number
}

export type Raster = {
  image: Image
  finalT: Float64Array
  last: Int32Array
  order: number[]
}

export const MIN_ALPHA = 1 / 255

export const MAX_ALPHA = 0.99

export const MIN_T = 1e-4

function bounds(s: Splat, width: number, height: number) {
  return {
    x0: Math.max(0, Math.floor(s.mean[0] - s.radius)),
    x1: Math.min(width - 1, Math.ceil(s.mean[0] + s.radius)),
    y0: Math.max(0, Math.floor(s.mean[1] - s.radius)),
    y1: Math.min(height - 1, Math.ceil(s.mean[1] + s.radius)),
  }
}

function power(s: Splat, dx: number, dy: number): number {
  const [a, b, c] = s.conic
  return -0.5 * (a * dx * dx + c * dy * dy) - b * dx * dy
}

export function rasterize(splats: Splat[], width: number, height: number, background: Vec3): Raster {
  const order = splats
    .map((_, i) => i)
    .filter((i) => splats[i].radius > 0)
    .sort((i, j) => splats[i].depth - splats[j].depth)
  const image = createImage(width, height)
  const T = new Float64Array(width * height).fill(1)
  const last = new Int32Array(width * height).fill(-1)
  for (let rank = 0; rank < order.length; rank++) {
    const s = splats[order[rank]]
    const { x0, x1, y0, y1 } = bounds(s, width, height)
    for (let py = y0; py <= y1; py++) {
      for (let px = x0; px <= x1; px++) {
        const p = py * width + px
        if (T[p] < MIN_T) continue
        const e = power(s, px + 0.5 - s.mean[0], py + 0.5 - s.mean[1])
        if (e > 0) continue
        const alpha = Math.min(MAX_ALPHA, s.opacity * Math.exp(e))
        if (alpha < MIN_ALPHA) continue
        for (let k = 0; k < 3; k++) image.data[p * 3 + k] += s.color[k] * alpha * T[p]
        T[p] *= 1 - alpha
        last[p] = rank
      }
    }
  }
  for (let p = 0; p < width * height; p++) {
    for (let k = 0; k < 3; k++) image.data[p * 3 + k] += T[p] * background[k]
  }
  return { image, finalT: T, last, order }
}

export type SplatGrad = {
  mean: Vec2
  conic: Vec3
  color: Vec3
  opacity: number
}

export function rasterizeBackward(
  splats: Splat[],
  raster: Raster,
  background: Vec3,
  dImage: Float64Array,
): SplatGrad[] {
  const { width, height } = raster.image
  const grads: SplatGrad[] = splats.map(() => ({ mean: [0, 0], conic: [0, 0, 0], color: [0, 0, 0], opacity: 0 }))
  const T = Float64Array.from(raster.finalT)
  const after = new Float64Array(width * height * 3)
  for (let p = 0; p < width * height; p++) {
    for (let k = 0; k < 3; k++) after[p * 3 + k] = T[p] * background[k]
  }
  for (let rank = raster.order.length - 1; rank >= 0; rank--) {
    const i = raster.order[rank]
    const s = splats[i]
    const g = grads[i]
    const { x0, x1, y0, y1 } = bounds(s, width, height)
    for (let py = y0; py <= y1; py++) {
      for (let px = x0; px <= x1; px++) {
        const p = py * width + px
        if (rank > raster.last[p]) continue
        const dx = px + 0.5 - s.mean[0]
        const dy = py + 0.5 - s.mean[1]
        const e = power(s, dx, dy)
        if (e > 0) continue
        const gauss = Math.exp(e)
        const raw = s.opacity * gauss
        const alpha = Math.min(MAX_ALPHA, raw)
        if (alpha < MIN_ALPHA) continue
        const before = T[p] / (1 - alpha)
        let dAlpha = 0
        for (let k = 0; k < 3; k++) {
          const dC = dImage[p * 3 + k]
          g.color[k] += dC * alpha * before
          dAlpha += dC * (s.color[k] * before - after[p * 3 + k] / (1 - alpha))
          after[p * 3 + k] += s.color[k] * alpha * before
        }
        T[p] = before
        if (raw > MAX_ALPHA) continue
        g.opacity += dAlpha * gauss
        const dPower = dAlpha * s.opacity * gauss
        const [a, b, c] = s.conic
        g.mean[0] += dPower * (a * dx + b * dy)
        g.mean[1] += dPower * (b * dx + c * dy)
        g.conic[0] += dPower * -0.5 * dx * dx
        g.conic[1] += dPower * -dx * dy
        g.conic[2] += dPower * -0.5 * dy * dy
      }
    }
  }
  return grads
}
