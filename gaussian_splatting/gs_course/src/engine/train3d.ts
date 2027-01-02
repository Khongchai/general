import type { Vec3 } from './math.ts'
import { quatToMat3 } from './math.ts'
import type { Camera } from './camera.ts'
import type { Image } from './image.ts'
import { Adam, gaussianRandom, logit, mseLoss, sigmoid } from './optim.ts'
import { emptyGaussians, MEAN, OPACITY, QUAT, row, SCALE, STRIDE, type Gaussians } from './gaussians.ts'
import { backward, render } from './render3d.ts'

export function initRandom(count: number, extent: number, rng: () => number): Gaussians {
  const g = emptyGaussians(count)
  for (let i = 0; i < count; i++) {
    const r = row(g, i)
    for (let k = 0; k < 3; k++) {
      r[MEAN + k] = (rng() * 2 - 1) * extent
      r[SCALE + k] = Math.log(0.08)
    }
    r[QUAT] = 1
    r[OPACITY] = logit(0.1)
  }
  return g
}

export const LEARNING_RATES_3D = [0.002, 0.002, 0.002, 0.01, 0.01, 0.01, 0.005, 0.005, 0.005, 0.005, 0.02, 0.02, 0.02, 0.05]

export function step(g: Gaussians, camera: Camera, target: Image, background: Vec3) {
  const result = render(g, camera, background)
  const { loss, grad } = mseLoss(result.raster.image, target)
  const { grads, splatGrads } = backward(g, camera, result, background, grad)
  return { loss, grads, splatGrads, image: result.raster.image, visible: result.projected.map((p) => p.visible) }
}

export type Stats3D = { gradSum: Float64Array; seen: Float64Array }

export function newStats3D(count: number): Stats3D {
  return { gradSum: new Float64Array(count), seen: new Float64Array(count) }
}

export function trackStats3D(stats: Stats3D, splatGrads: { mean: [number, number] }[], visible: boolean[]): void {
  splatGrads.forEach((g, i) => {
    if (!visible[i]) return
    stats.gradSum[i] += Math.hypot(g.mean[0], g.mean[1])
    stats.seen[i] += 1
  })
}

export type Densify3DOptions = { gradThreshold: number; sizeThreshold: number; minOpacity: number; maxCount: number }

export function densify3D(
  g: Gaussians,
  adam: Adam,
  stats: Stats3D,
  options: Densify3DOptions,
  rng: () => number,
): { g: Gaussians; adam: Adam } {
  const rows: { source: number; values: Float64Array; fresh: boolean }[] = []
  for (let i = 0; i < g.count; i++) {
    const r = row(g, i).slice()
    if (sigmoid(r[OPACITY]) < options.minOpacity) continue
    const average = stats.seen[i] > 0 ? stats.gradSum[i] / stats.seen[i] : 0
    const room = rows.length + (g.count - i) < options.maxCount
    if (average <= options.gradThreshold || !room) {
      rows.push({ source: i, values: r, fresh: false })
      continue
    }
    const s: Vec3 = [Math.exp(r[SCALE]), Math.exp(r[SCALE + 1]), Math.exp(r[SCALE + 2])]
    if (Math.max(...s) < options.sizeThreshold) {
      rows.push({ source: i, values: r, fresh: false })
      rows.push({ source: i, values: r.slice(), fresh: true })
      continue
    }
    const rot = quatToMat3([r[QUAT], r[QUAT + 1], r[QUAT + 2], r[QUAT + 3]])
    for (let k = 0; k < 2; k++) {
      const child = r.slice()
      const z = [gaussianRandom(rng) * s[0], gaussianRandom(rng) * s[1], gaussianRandom(rng) * s[2]]
      for (let a = 0; a < 3; a++) {
        child[MEAN + a] += rot[a * 3] * z[0] + rot[a * 3 + 1] * z[1] + rot[a * 3 + 2] * z[2]
        child[SCALE + a] -= Math.log(1.6)
      }
      rows.push({ source: i, values: child, fresh: true })
    }
  }
  const next = emptyGaussians(rows.length)
  const nextAdam = new Adam(rows.length * STRIDE)
  nextAdam.t = adam.t
  rows.forEach((r, j) => {
    next.params.set(r.values, j * STRIDE)
    if (!r.fresh) {
      nextAdam.m.set(adam.m.subarray(r.source * STRIDE, (r.source + 1) * STRIDE), j * STRIDE)
      nextAdam.v.set(adam.v.subarray(r.source * STRIDE, (r.source + 1) * STRIDE), j * STRIDE)
    }
  })
  return { g: next, adam: nextAdam }
}
