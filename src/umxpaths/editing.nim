## What the editor commands do, as text in, text out.
import std/[os, strutils]
import rparse, pathlists, drawing, render

type
  DrawSettings* = object
    show*: string
    means*: bool
  Edited* = object
    text*, message*, file*: string

proc options(s: DrawSettings): Options =
  result = defaultOptions()
  result.show = parseEnum[Show](s.show)
  result.means = s.means

proc listAt(src: Source; line: int): PathList =
  result = src.pick(line = line)
  if result.issues.len > 0:
    let i = result.issues[0]
    raise newException(ValueError, result.name & ", line " & $lineOf(src.text, i.at) & ": " & i.msg)

proc checkList*(text: string; line: int): string =
  ## The name of the list at `line`; raises when there is none to edit.
  readSource(text).listAt(line).name

proc withLink(text: string; line: int; link: string): string =
  ## `link` on its own line below the org block holding `line`, unless it is
  ## already there before the next block or heading.
  var lines = text.split('\n')
  var e = line - 1
  while e < lines.len and not lines[e].strip.toLowerAscii.startsWith("#+end_src"): inc e
  if e >= lines.len: return text
  var i = e + 1
  while i < lines.len and not lines[i].startsWith("*") and not lines[i].strip.toLowerAscii.startsWith("#+begin_src"):
    if lines[i].strip == link: return text
    inc i
  lines.insert(link, e + 1)
  lines.insert("", e + 1)
  lines.join("\n")

proc drawList*(text: string; line: int; path, format: string; s: DrawSettings): Edited =
  ## Draw the list at 1-based `line` of `text` (the file `path`) next to it.
  let src = readSource(text)
  let l = src.listAt(line)
  let (dir, name, ext) = splitFile(path)
  var safe = ""
  for c in l.name: safe.add (if c.isAlphaNumeric or c in {'_', '-', '.'}: c else: '_')
  let file = name & "-" & safe & "." & format
  let d = draw(l, s.options, textWidth)
  d.save(dir / file)
  result = Edited(text: text, file: dir / file, message: $d.vars.len & " variables, " & $d.edges.len & " paths in " & file)
  if ext.toLowerAscii == ".org": result.text = withLink(text, l.line, "[[file:" & file & "]]")

proc placeList*(text: string; line: int; s: DrawSettings): Edited =
  let src = readSource(text)
  let l = src.listAt(line)
  let d = draw(l, s.options, textWidth)
  Edited(text: src.withPlaces(l, d.places), message: "positions of " & l.name & " written below it")
