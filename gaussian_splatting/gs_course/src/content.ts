export type Block =
  | { t: 'html'; id: string; kind: 'title' | 'part' | 'heading' | 'text' | 'lead' | 'item' | 'table'; html: string }
  | { t: 'code'; id: string; kind: 'ts' | 'sh' | 'art'; columns: number; lines: string[] }
  | { t: 'fold'; id: string; summary: string; blocks: Block[] }
  | { t: 'visual'; id: string; visual: string; title: string }

export type Chapter = { n: number; title: string; part: string; blocks: Block[] }
