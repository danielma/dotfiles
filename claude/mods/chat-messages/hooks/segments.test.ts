import { expect, test } from "claude-code/testing"

import { splitSegments } from "./segments"

test("prose alone is one prose segment", () => {
  expect(splitSegments("One paragraph.\n\nAnother.")).toEqual([
    { kind: "prose", text: "One paragraph.\n\nAnother." },
  ])
})

test("a code fence between paragraphs is its own wide segment", () => {
  const markdown = ["Before.", "", "```swift", "let x = 1", "", "let y = 2", "```", "", "After."].join("\n")

  expect(splitSegments(markdown)).toEqual([
    { kind: "prose", text: "Before." },
    { kind: "wide", text: "```swift\nlet x = 1\n\nlet y = 2\n```" },
    { kind: "prose", text: "After." },
  ])
})

test("a table is wide", () => {
  const markdown = ["Here:", "", "| a | b |", "|---|---|", "| 1 | 2 |"].join("\n")

  expect(splitSegments(markdown)).toEqual([
    { kind: "prose", text: "Here:" },
    { kind: "wide", text: "| a | b |\n|---|---|\n| 1 | 2 |" },
  ])
})

test("a pipe inside a fence stays in the fence", () => {
  const markdown = ["```sh", "ls | wc -l", "```"].join("\n")

  expect(splitSegments(markdown)).toEqual([{ kind: "wide", text: "```sh\nls | wc -l\n```" }])
})
