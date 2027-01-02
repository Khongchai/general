export const STRIDE = 14
export const MEAN = 0
export const SCALE = 3
export const QUAT = 6
export const SH = 10
export const OPACITY = 13

export type Gaussians = {
  count: number
  params: Float64Array
  shDegree: number
  shRest: Float64Array
}

export function restCount(degree: number): number {
  return (degree + 1) * (degree + 1) - 1
}

export function emptyGaussians(count: number, shDegree = 0): Gaussians {
  return {
    count,
    params: new Float64Array(count * STRIDE),
    shDegree,
    shRest: new Float64Array(count * restCount(shDegree) * 3),
  }
}

export function row(g: Gaussians, i: number): Float64Array {
  return g.params.subarray(i * STRIDE, (i + 1) * STRIDE)
}
