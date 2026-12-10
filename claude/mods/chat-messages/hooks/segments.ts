// Prose wraps to the reading width; code fences and tables keep the
// terminal's full width, since wrapping them breaks their lines apart.
export type Segment = { kind: "prose" | "wide"; text: string }

type Line = { kind: Segment["kind"]; text: string }

const FENCE = /^\s{0,3}(```|~~~)/
const TABLE_ROW = /^\s*\|/

const classify = (lines: readonly string[]): Line[] =>
  lines.reduce<{ isInFence: boolean; classified: Line[] }>(
    ({ isInFence, classified }, text) => {
      const isFenceLine = FENCE.test(text)
      const isWide = isInFence || isFenceLine || TABLE_ROW.test(text)

      return {
        isInFence: isFenceLine ? !isInFence : isInFence,
        classified: [...classified, { kind: isWide ? "wide" : "prose", text }],
      }
    },
    { isInFence: false, classified: [] },
  ).classified

const group = (lines: readonly Line[]): Segment[] =>
  lines.reduce<Segment[]>((segments, line) => {
    const last = segments.at(-1)

    if (last !== undefined && last.kind === line.kind) {
      return [...segments.slice(0, -1), { kind: last.kind, text: `${last.text}\n${line.text}` }]
    } else {
      return [...segments, { kind: line.kind, text: line.text }]
    }
  }, [])

export const splitSegments = (markdown: string): Segment[] =>
  group(classify(markdown.split("\n")))
    .map(segment => ({ ...segment, text: segment.text.replace(/^\s*\n|\n\s*$/g, "") }))
    .filter(segment => segment.text.trim() !== "")
