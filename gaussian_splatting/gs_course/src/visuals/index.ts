import type { Visual } from '../kit.ts'
import { construction } from './build.ts'
import { cameras } from './cameras.ts'
import { idea } from './idea.ts'
import { learning } from './learning.ts'
import { vectors } from './vectors.ts'

export const visuals: Visual[] = [...idea, ...vectors, ...cameras, ...learning, ...construction]
