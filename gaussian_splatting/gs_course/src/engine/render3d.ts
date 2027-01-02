import { covariance3, diag3, mul3, normalize, quatToMat3, sub, transpose3, type Mat3, type Quat, type Vec3 } from './math.ts'
import { cameraCenter, toCamera, type Camera } from './camera.ts'
import { MEAN, OPACITY, QUAT, restCount, row, SCALE, SH, STRIDE, type Gaussians } from './gaussians.ts'
import { rasterize, rasterizeBackward, type Raster, type Splat } from './raster.ts'

export const C0 = 0.28209479177387814

export const C1 = 0.4886025119029199

export const C2 = [1.0925484305920792, -1.0925484305920792, 0.31539156525252005, -1.0925484305920792, 0.5462742152960396]

export const C3 = [
  -0.5900435899266435, 2.890611442640554, -0.4570457994644658, 0.3731763325901154,
  -0.4570457994644658, 1.445305721320277, -0.5900435899266435,
]

export const NEAR = 0.2

export const LOW_PASS = 0.3

export function shBasis(degree: number, d: Vec3): number[] {
  const [x, y, z] = d
  const b = [C0]
  if (degree > 0) b.push(-C1 * y, C1 * z, -C1 * x)
  if (degree > 1) {
    const [xx, yy, zz] = [x * x, y * y, z * z]
    b.push(C2[0] * x * y, C2[1] * y * z, C2[2] * (2 * zz - xx - yy), C2[3] * x * z, C2[4] * (xx - yy))
  }
  if (degree > 2) {
    const [xx, yy, zz] = [x * x, y * y, z * z]
    b.push(
      C3[0] * y * (3 * xx - yy),
      C3[1] * x * y * z,
      C3[2] * y * (4 * zz - xx - yy),
      C3[3] * z * (2 * zz - 3 * xx - 3 * yy),
      C3[4] * x * (4 * zz - xx - yy),
      C3[5] * z * (xx - yy),
      C3[6] * x * (xx - 3 * yy),
    )
  }
  return b
}

export function shColor(g: Gaussians, i: number, direction: Vec3): { color: Vec3; raw: Vec3 } {
  const r = row(g, i)
  const basis = shBasis(g.shDegree, direction)
  const rest = restCount(g.shDegree)
  const raw: Vec3 = [0.5, 0.5, 0.5]
  for (let c = 0; c < 3; c++) {
    raw[c] += basis[0] * r[SH + c]
    for (let k = 1; k < basis.length; k++) raw[c] += basis[k] * g.shRest[(i * rest + k - 1) * 3 + c]
  }
  return { color: [Math.max(0, raw[0]), Math.max(0, raw[1]), Math.max(0, raw[2])], raw }
}

export type Projected = {
  splat: Splat
  visible: boolean
  cam: Vec3
  T: Mat3
  sigma: Mat3
  raw: Vec3
}

const hidden: Splat = { mean: [0, 0], conic: [0, 0, 0], radius: 0, color: [0, 0, 0], opacity: 0, depth: 0 }

export function projectGaussian(g: Gaussians, i: number, camera: Camera, center: Vec3): Projected {
  const r = row(g, i)
  const mean: Vec3 = [r[MEAN], r[MEAN + 1], r[MEAN + 2]]
  const cam = toCamera(camera, mean)
  const [x, y, z] = cam
  const none = { splat: hidden, visible: false, cam, T: diag3([0, 0, 0]), sigma: diag3([0, 0, 0]), raw: [0, 0, 0] as Vec3 }
  if (z < NEAR) return none
  const limitX = (1.3 * camera.width) / (2 * camera.fx)
  const limitY = (1.3 * camera.height) / (2 * camera.fy)
  if (Math.abs(x / z) > limitX || Math.abs(y / z) > limitY) return none
  const s: Vec3 = [Math.exp(r[SCALE]), Math.exp(r[SCALE + 1]), Math.exp(r[SCALE + 2])]
  const q: Quat = [r[QUAT], r[QUAT + 1], r[QUAT + 2], r[QUAT + 3]]
  const sigma = covariance3(s, q)
  const { fx, fy } = camera
  const J: Mat3 = [fx / z, 0, (-fx * x) / (z * z), 0, fy / z, (-fy * y) / (z * z), 0, 0, 0]
  const T = mul3(J, camera.R)
  const cov = mul3(mul3(T, sigma), transpose3(T))
  const a = cov[0] + LOW_PASS
  const b = cov[1]
  const c = cov[4] + LOW_PASS
  const det = a * c - b * b
  if (det <= 0) return none
  const mid = (a + c) / 2
  const lambda = mid + Math.sqrt(Math.max(0.1, mid * mid - det))
  const { color, raw } = shColor(g, i, normalize(sub(mean, center)))
  return {
    splat: {
      mean: [fx * (x / z) + camera.cx, fy * (y / z) + camera.cy],
      conic: [c / det, -b / det, a / det],
      radius: Math.ceil(3 * Math.sqrt(lambda)),
      color,
      opacity: 1 / (1 + Math.exp(-r[OPACITY])),
      depth: z,
    },
    visible: true,
    cam,
    T,
    sigma,
    raw,
  }
}

export type Render = { projected: Projected[]; raster: Raster }

export function render(g: Gaussians, camera: Camera, background: Vec3): Render {
  const center = cameraCenter(camera)
  const projected = Array.from({ length: g.count }, (_, i) => projectGaussian(g, i, camera, center))
  const raster = rasterize(projected.map((p) => p.splat), camera.width, camera.height, background)
  return { projected, raster }
}

function sym3(m: Mat3): Mat3 {
  return m.map((_, k) => (m[k] + m[(k % 3) * 3 + Math.floor(k / 3)]) / 2) as Mat3
}

export function backward(g: Gaussians, camera: Camera, result: Render, background: Vec3, dImage: Float64Array) {
  const splatGrads = rasterizeBackward(result.projected.map((p) => p.splat), result.raster, background, dImage)
  const grads = new Float64Array(g.count * STRIDE)
  const { fx, fy } = camera
  for (let i = 0; i < g.count; i++) {
    const p = result.projected[i]
    if (!p.visible) continue
    const sg = splatGrads[i]
    const r = row(g, i)
    const out = grads.subarray(i * STRIDE, (i + 1) * STRIDE)
    for (let c = 0; c < 3; c++) out[SH + c] = p.raw[c] > 0 ? C0 * sg.color[c] : 0
    const o = p.splat.opacity
    out[OPACITY] = sg.opacity * o * (1 - o)

    const [A, B, C] = p.splat.conic
    const K = [A, B, B, C]
    const gK = [sg.conic[0], sg.conic[1] / 2, sg.conic[1] / 2, sg.conic[2]]
    const kg = [K[0] * gK[0] + K[1] * gK[2], K[0] * gK[1] + K[1] * gK[3], K[2] * gK[0] + K[3] * gK[2], K[2] * gK[1] + K[3] * gK[3]]
    const gS = [
      -(kg[0] * K[0] + kg[1] * K[2]), -(kg[0] * K[1] + kg[1] * K[3]),
      -(kg[2] * K[0] + kg[3] * K[2]), -(kg[2] * K[1] + kg[3] * K[3]),
    ]
    const G: Mat3 = [gS[0], gS[1], 0, gS[2], gS[3], 0, 0, 0, 0]
    const dT = mul3(mul3(G, p.T), p.sigma).map((v) => 2 * v) as Mat3
    const dSigma = sym3(mul3(mul3(transpose3(p.T), G), p.T))
    const dJ = mul3(dT, transpose3(camera.R))

    const [x, y, z] = p.cam
    const dCam: Vec3 = [
      (sg.mean[0] * fx) / z + dJ[2] * (-fx / (z * z)),
      (sg.mean[1] * fy) / z + dJ[5] * (-fy / (z * z)),
      (-sg.mean[0] * fx * x) / (z * z) - (sg.mean[1] * fy * y) / (z * z)
        + dJ[0] * (-fx / (z * z)) + dJ[2] * ((2 * fx * x) / (z * z * z))
        + dJ[4] * (-fy / (z * z)) + dJ[5] * ((2 * fy * y) / (z * z * z)),
    ]
    const Rt = transpose3(camera.R)
    for (let k = 0; k < 3; k++) out[MEAN + k] = Rt[k * 3] * dCam[0] + Rt[k * 3 + 1] * dCam[1] + Rt[k * 3 + 2] * dCam[2]

    const s: Vec3 = [Math.exp(r[SCALE]), Math.exp(r[SCALE + 1]), Math.exp(r[SCALE + 2])]
    const q: Quat = [r[QUAT], r[QUAT + 1], r[QUAT + 2], r[QUAT + 3]]
    const rot = quatToMat3(q)
    const M = mul3(rot, diag3(s))
    const dM = mul3(dSigma, M).map((v) => 2 * v) as Mat3
    for (let j = 0; j < 3; j++) {
      const ds = dM[j] * rot[j] + dM[3 + j] * rot[3 + j] + dM[6 + j] * rot[6 + j]
      out[SCALE + j] = ds * s[j]
    }
    const dR = dM.map((v, k) => v * s[k % 3]) as Mat3
    const n = Math.hypot(...q)
    const [w, qx, qy, qz] = q.map((v) => v / n)
    const dqn = [
      2 * (-qz * dR[1] + qy * dR[2] + qz * dR[3] - qx * dR[5] - qy * dR[6] + qx * dR[7]),
      2 * (qy * dR[1] + qz * dR[2] + qy * dR[3] - 2 * qx * dR[4] - w * dR[5] + qz * dR[6] + w * dR[7] - 2 * qx * dR[8]),
      2 * (-2 * qy * dR[0] + qx * dR[1] + w * dR[2] + qx * dR[3] + qz * dR[5] - w * dR[6] + qz * dR[7] - 2 * qy * dR[8]),
      2 * (-2 * qz * dR[0] - w * dR[1] + qx * dR[2] + w * dR[3] - 2 * qz * dR[4] + qy * dR[5] + qx * dR[6] + qy * dR[7]),
    ]
    const qn = [w, qx, qy, qz]
    const along = dqn.reduce((acc, v, k) => acc + v * qn[k], 0)
    for (let k = 0; k < 4; k++) out[QUAT + k] = (dqn[k] - qn[k] * along) / n
  }
  return { grads, splatGrads }
}
