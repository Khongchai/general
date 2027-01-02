export type Vec2 = [number, number]
export type Vec3 = [number, number, number]
export type Mat2 = [number, number, number, number]
export type Mat3 = [number, number, number, number, number, number, number, number, number]
export type Quat = [number, number, number, number]

export function add(a: Vec3, b: Vec3): Vec3 {
  return [a[0] + b[0], a[1] + b[1], a[2] + b[2]]
}

export function sub(a: Vec3, b: Vec3): Vec3 {
  return [a[0] - b[0], a[1] - b[1], a[2] - b[2]]
}

export function scale(a: Vec3, s: number): Vec3 {
  return [a[0] * s, a[1] * s, a[2] * s]
}

export function dot(a: Vec3, b: Vec3): number {
  return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}

export function cross(a: Vec3, b: Vec3): Vec3 {
  return [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]
}

export function length(a: Vec3): number {
  return Math.sqrt(dot(a, a))
}

export function normalize(a: Vec3): Vec3 {
  return scale(a, 1 / length(a))
}

export function identity3(): Mat3 {
  return [1, 0, 0, 0, 1, 0, 0, 0, 1]
}

export function diag3(v: Vec3): Mat3 {
  return [v[0], 0, 0, 0, v[1], 0, 0, 0, v[2]]
}

export function mul3(a: Mat3, b: Mat3): Mat3 {
  const out = new Array(9).fill(0) as Mat3
  for (let r = 0; r < 3; r++) {
    for (let c = 0; c < 3; c++) {
      out[r * 3 + c] = a[r * 3] * b[c] + a[r * 3 + 1] * b[3 + c] + a[r * 3 + 2] * b[6 + c]
    }
  }
  return out
}

export function transpose3(m: Mat3): Mat3 {
  return [m[0], m[3], m[6], m[1], m[4], m[7], m[2], m[5], m[8]]
}

export function mulVec3(m: Mat3, v: Vec3): Vec3 {
  return [
    m[0] * v[0] + m[1] * v[1] + m[2] * v[2],
    m[3] * v[0] + m[4] * v[1] + m[5] * v[2],
    m[6] * v[0] + m[7] * v[1] + m[8] * v[2],
  ]
}

export function det2(m: Mat2): number {
  return m[0] * m[3] - m[1] * m[2]
}

export function inverse2(m: Mat2): Mat2 {
  const d = det2(m)
  return [m[3] / d, -m[1] / d, -m[2] / d, m[0] / d]
}

export function mul2(a: Mat2, b: Mat2): Mat2 {
  return [
    a[0] * b[0] + a[1] * b[2],
    a[0] * b[1] + a[1] * b[3],
    a[2] * b[0] + a[3] * b[2],
    a[2] * b[1] + a[3] * b[3],
  ]
}

export function eigenvalues2(m: Mat2): Vec2 {
  const mid = (m[0] + m[3]) / 2
  const root = Math.sqrt(Math.max(0, mid * mid - det2(m)))
  return [mid + root, mid - root]
}

export function rotation2(theta: number): Mat2 {
  const c = Math.cos(theta)
  const s = Math.sin(theta)
  return [c, -s, s, c]
}

export function quatToMat3(q: Quat): Mat3 {
  const n = Math.hypot(q[0], q[1], q[2], q[3])
  const w = q[0] / n
  const x = q[1] / n
  const y = q[2] / n
  const z = q[3] / n
  return [
    1 - 2 * (y * y + z * z), 2 * (x * y - w * z), 2 * (x * z + w * y),
    2 * (x * y + w * z), 1 - 2 * (x * x + z * z), 2 * (y * z - w * x),
    2 * (x * z - w * y), 2 * (y * z + w * x), 1 - 2 * (x * x + y * y),
  ]
}

export function axisAngleToQuat(axis: Vec3, angle: number): Quat {
  const a = normalize(axis)
  const s = Math.sin(angle / 2)
  return [Math.cos(angle / 2), a[0] * s, a[1] * s, a[2] * s]
}

export function covariance3(s: Vec3, q: Quat): Mat3 {
  const m = mul3(quatToMat3(q), diag3(s))
  return mul3(m, transpose3(m))
}
