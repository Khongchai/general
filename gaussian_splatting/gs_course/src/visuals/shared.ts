import { emptyGaussians, type Gaussians } from '../engine/gaussians.ts'
import type { Image } from '../engine/image.ts'
import type { Vec3 } from '../engine/math.ts'
import { SPHERES_BASE64, SPHERES_COUNT } from '../scene-data.ts'

export const white: Vec3 = [1, 1, 1]

let trained: Gaussians | null = null

export function trainedSpheres(): Gaussians {
  if (trained) return trained
  const bytes = Uint8Array.from(atob(SPHERES_BASE64), (c) => c.charCodeAt(0))
  trained = emptyGaussians(SPHERES_COUNT)
  trained.params.set(new Float32Array(bytes.buffer))
  return trained
}

export function copyGaussians(g: Gaussians): Gaussians {
  return { ...g, params: g.params.slice(), shRest: g.shRest.slice() }
}

export function errorOf(a: Image, b: Image): { mse: number; l1: number } {
  let mse = 0
  let l1 = 0
  for (let i = 0; i < a.data.length; i++) {
    const d = a.data[i] - b.data[i]
    mse += (d * d) / a.data.length
    l1 += Math.abs(d) / a.data.length
  }
  return { mse, l1 }
}
