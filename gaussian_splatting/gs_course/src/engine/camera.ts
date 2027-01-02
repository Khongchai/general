import { cross, mulVec3, normalize, scale, sub, transpose3, add, type Mat3, type Vec3 } from './math.ts'

export type Camera = {
  R: Mat3
  t: Vec3
  fx: number
  fy: number
  cx: number
  cy: number
  width: number
  height: number
}

export function lookAt(eye: Vec3, target: Vec3, up: Vec3, fovY: number, width: number, height: number): Camera {
  const forward = normalize(sub(target, eye))
  const right = normalize(cross(forward, up))
  const down = cross(forward, right)
  const R: Mat3 = [...right, ...down, ...forward] as Mat3
  const f = height / 2 / Math.tan(fovY / 2)
  return { R, t: scale(mulVec3(R, eye), -1), fx: f, fy: f, cx: width / 2, cy: height / 2, width, height }
}

export function toCamera(camera: Camera, p: Vec3): Vec3 {
  return add(mulVec3(camera.R, p), camera.t)
}

export function cameraCenter(camera: Camera): Vec3 {
  return scale(mulVec3(transpose3(camera.R), camera.t), -1)
}

export function projectPoint(camera: Camera, p: Vec3): [number, number, number] {
  const [x, y, z] = toCamera(camera, p)
  return [camera.fx * (x / z) + camera.cx, camera.fy * (y / z) + camera.cy, z]
}
