## The few shapes the canvas and the open-file page are made of, in points.
import std/unicode
import drawing, render

type Button* = tuple[x0, y0, x1, y1: float; caption, act: string; on: bool]

const Accent* = "#2f6fde"

proc box*(x0, y0, x1, y1: float; fill: string; stroke = ""; width = 1.0): Shape =
  Shape(kind: skPoly, pts: @[(x0, y0), (x1, y0), (x1, y1), (x0, y1)], fill: fill, stroke: stroke, width: width)

proc write*(text: string; x, y, size: float; colour = "#202020"): Shape =
  ## Text from its left edge, centred on `y`.
  Shape(kind: skText, pts: @[(x + textWidth(text, size) / 2, y)], text: text, size: size, fill: colour)

proc clip*(text: string; width, size: float; keepEnd = false): string =
  ## `text` cut to `width`, with … where something is missing: at the end, or
  ## at the start, which suits a long path.
  if textWidth(text, size) <= width: return text
  let all = text.toRunes
  var (a, b) = (0, all.len)                  # how many runes fit, by halving
  while a < b:
    let n = (a + b + 1) div 2
    let part = if keepEnd: "…" & $all[^n .. ^1] else: $all[0 ..< n] & "…"
    if textWidth(part, size) <= width: a = n else: b = n - 1
  if a > 0: result = if keepEnd: "…" & $all[^a .. ^1] else: $all[0 ..< a] & "…"

proc hit*(b: Button; p: Pt): bool = p.x >= b.x0 and p.x <= b.x1 and p.y >= b.y0 and p.y <= b.y1

proc shapes*(b: Button): seq[Shape] =
  result.add box(b.x0, b.y0, b.x1, b.y1, (if b.on: Accent else: "#ffffff"), (if b.on: Accent else: "#c4c4cc"))
  result.add Shape(kind: skText, pts: @[((b.x0 + b.x1) / 2, (b.y0 + b.y1) / 2)], text: b.caption, size: 13,
                   fill: (if b.on: "#ffffff" else: "#202020"))
