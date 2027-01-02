import { add, dot, mulVec3, normalize, scale, sub, transpose3, type Vec3 } from './math.ts'
import { cameraCenter, lookAt, type Camera } from './camera.ts'
import { createImage, type Image } from './image.ts'

export type Sphere = { center: Vec3; radius: number; color: Vec3 }

export const SPHERES: Sphere[] = [
  { center: [0, 0, 0], radius: 0.6, color: [0.9, 0.2, 0.15] },
  { center: [0.75, -0.35, 0.3], radius: 0.35, color: [0.2, 0.7, 0.25] },
  { center: [-0.6, -0.45, 0.45], radius: 0.3, color: [0.2, 0.35, 0.9] },
  { center: [0.1, 0.65, -0.4], radius: 0.25, color: [0.95, 0.8, 0.2] },
]

const LIGHT = normalize([0.5, -1, -0.6])

function shade(origin: Vec3, direction: Vec3, spheres: Sphere[], background: Vec3): Vec3 {
  let best = Infinity
  let color = background
  for (const s of spheres) {
    const oc = sub(origin, s.center)
    const b = dot(oc, direction)
    const c = dot(oc, oc) - s.radius * s.radius
    const disc = b * b - c
    if (disc < 0) continue
    const t = -b - Math.sqrt(disc)
    if (t <= 0 || t >= best) continue
    best = t
    const normal = normalize(sub(add(origin, scale(direction, t)), s.center))
    color = scale(s.color, 0.35 + 0.65 * Math.max(0, -dot(normal, LIGHT)))
  }
  return color
}

export function raytrace(camera: Camera, spheres: Sphere[], background: Vec3, samples = 2): Image {
  const image = createImage(camera.width, camera.height)
  const origin = cameraCenter(camera)
  const toWorld = transpose3(camera.R)
  for (let py = 0; py < camera.height; py++) {
    for (let px = 0; px < camera.width; px++) {
      const sum: Vec3 = [0, 0, 0]
      for (let sy = 0; sy < samples; sy++) {
        for (let sx = 0; sx < samples; sx++) {
          const u = (px + (sx + 0.5) / samples - camera.cx) / camera.fx
          const v = (py + (sy + 0.5) / samples - camera.cy) / camera.fy
          const direction = normalize(mulVec3(toWorld, [u, v, 1]))
          const c = shade(origin, direction, spheres, background)
          for (let k = 0; k < 3; k++) sum[k] += c[k] / (samples * samples)
        }
      }
      image.data.set(sum, (py * camera.width + px) * 3)
    }
  }
  return image
}

export function orbitCameras(count: number, distance: number, size: number, elevations: number[]): Camera[] {
  const cameras: Camera[] = []
  for (let i = 0; i < count; i++) {
    const azimuth = (2 * Math.PI * i) / count
    const elevation = elevations[i % elevations.length]
    const eye: Vec3 = [
      distance * Math.cos(elevation) * Math.sin(azimuth),
      distance * Math.sin(elevation),
      distance * Math.cos(elevation) * Math.cos(azimuth),
    ]
    cameras.push(lookAt(eye, [0, 0, 0], [0, 1, 0], (50 * Math.PI) / 180, size, size))
  }
  return cameras
}
