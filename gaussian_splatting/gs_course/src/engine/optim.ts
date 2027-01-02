import type { Image } from './image.ts'

export const sigmoid = (x: number) => 1 / (1 + Math.exp(-x))

export const logit = (p: number) => Math.log(p / (1 - p))

export function mulberry32(seed: number): () => number {
  return () => {
    seed = (seed + 0x6d2b79f5) | 0
    let t = Math.imul(seed ^ (seed >>> 15), 1 | seed)
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}

export function gaussianRandom(rng: () => number): number {
  return Math.sqrt(-2 * Math.log(1 - rng())) * Math.cos(2 * Math.PI * rng())
}

export function mseLoss(rendered: Image, target: Image): { loss: number; grad: Float64Array } {
  const n = rendered.data.length
  const grad = new Float64Array(n)
  let loss = 0
  for (let i = 0; i < n; i++) {
    const d = rendered.data[i] - target.data[i]
    loss += (d * d) / n
    grad[i] = (2 * d) / n
  }
  return { loss, grad }
}

export function psnr(mse: number): number {
  return 10 * Math.log10(1 / mse)
}

export function gradientCheck(
  loss: () => number,
  params: Float64Array,
  analytic: Float64Array,
  indices: number[],
  h = 1e-6,
): number {
  let worst = 0
  for (const j of indices) {
    const keep = params[j]
    params[j] = keep + h
    const up = loss()
    params[j] = keep - h
    const down = loss()
    params[j] = keep
    const numeric = (up - down) / (2 * h)
    const scale = Math.abs(numeric) + Math.abs(analytic[j])
    if (scale < 1e-9) continue
    worst = Math.max(worst, Math.abs(numeric - analytic[j]) / scale)
  }
  return worst
}

export class Adam {
  m: Float64Array
  v: Float64Array
  t = 0
  constructor(size: number) {
    this.m = new Float64Array(size)
    this.v = new Float64Array(size)
  }
  step(params: Float64Array, grads: Float64Array, lr: number[]): void {
    this.t++
    const b1 = 0.9
    const b2 = 0.999
    const c1 = 1 - b1 ** this.t
    const c2 = 1 - b2 ** this.t
    for (let i = 0; i < params.length; i++) {
      this.m[i] = b1 * this.m[i] + (1 - b1) * grads[i]
      this.v[i] = b2 * this.v[i] + (1 - b2) * grads[i] * grads[i]
      params[i] -= (lr[i % lr.length] * (this.m[i] / c1)) / (Math.sqrt(this.v[i] / c2) + 1e-8)
    }
  }
}
