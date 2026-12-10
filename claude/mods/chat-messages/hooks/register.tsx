import type { Register } from "claude-code"

import { splitSegments } from "./segments"

const READING_COLUMNS = 100
const GUTTER_COLUMNS = 2

const readingColumns = (columns: number | undefined): number | undefined =>
  columns === undefined ? undefined : Math.min(columns, READING_COLUMNS)

export const register: Register = on => {
  on("ui.render", { component: "AssistantMessage" }, ($, e, next) => {
    if (e.surface === "terminal" && e.props.isSummary === undefined) {
      const { Box, Markdown, Text } = $.ui.resolve(e)
      const reading = readingColumns(e.viewport?.columns)
      const proseColumns = reading === undefined ? undefined : reading - GUTTER_COLUMNS

      return (
        <Box flexDirection="row">
          <Box width={GUTTER_COLUMNS} flexShrink={0}>
            <Text>{e.props.isFirstOfReply ? "⏺" : " "}</Text>
          </Box>
          <Box flexDirection="column" flexGrow={1} gap={1}>
            {splitSegments(e.props.text).map((segment, index) => (
              <Box key={`${index}`} width={segment.kind === "prose" ? proseColumns : undefined}>
                <Markdown text={segment.text} />
              </Box>
            ))}
          </Box>
        </Box>
      )
    } else {
      return next(e)
    }
  })

  on("ui.render", { component: "UserMessage" }, ($, e, next) => {
    if (e.surface === "terminal" && e.props.origin.kind === "composer") {
      const { Box, Text } = $.ui.resolve(e)
      return (
        <Box width={readingColumns(e.viewport?.columns)} flexDirection="column" alignItems="flex-start">
          <Box borderStyle="round" borderColor="subtle" paddingX={1}>
            <Text>{e.props.text}</Text>
          </Box>
        </Box>
      )
    } else {
      return next(e)
    }
  })
}
