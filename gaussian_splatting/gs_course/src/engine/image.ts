export type Image = { width: number; height: number; data: Float64Array }

export function createImage(width: number, height: number, fill: [number, number, number] = [0, 0, 0]): Image {
  const data = new Float64Array(width * height * 3)
  for (let i = 0; i < width * height; i++) data.set(fill, i * 3)
  return { width, height, data }
}
