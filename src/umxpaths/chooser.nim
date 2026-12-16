## The open-file page: folders and R files, then the path lists of a file that
## has several. Like the canvas it knows no window, so that it looks and works
## the same on every system and tests can drive it.
import std/[os, strutils, unicode, options, algorithm, times]
import drawing, render, pathlists, arrows, widgets

type
  RowKind = enum rkFolder, rkFile, rkNew, rkList
  Row = object
    kind: RowKind
    name, note, path: string
    line: int
  Choice* = tuple[file, name: string; line: int]
  Chooser* = object
    folder*: string                        ## "" on Windows: the drives
    file*: string                          ## set while its path lists are shown
    filter*: string                        ## typed: part of a name, a path, or a new name
    all, rows: seq[Row]                    ## what there is, and what the filter leaves
    row, top: int                          ## the selected row, and the first in view
    w, h: float
    msg*: string
    canCancel: bool
    cancelled*: bool
    choice*: Option[Choice]

const
  Extensions = [".r", ".org", ".rmd", ".qmd"]
  Margin = 24.0
  ListY = 134.0                            ## where the rows start
  FootH = 58.0
  RowH = 28.0

proc byName(a, b: Row): int =
  result = cmp(a.kind, b.kind)
  if result == 0: result = cmpIgnoreCase(a.name, b.name)

proc drives(): seq[Row] =
  when defined(windows):
    for d in 'A' .. 'Z':
      let path = d & ":\\"
      if dirExists(path): result.add Row(kind: rkFolder, name: path, path: path)

proc listing(folder: string): seq[Row] =
  ## Folders and R files, without the hidden ones. Raises OSError if `folder`
  ## cannot be read.
  if folder.len == 0: return drives()
  for kind, path in walkDir(folder, checkDir = true):
    let name = extractFilename(path)
    if not name.startsWith("."):
      if kind in {pcDir, pcLinkToDir}: result.add Row(kind: rkFolder, name: name, path: path)
      elif splitFile(name).ext.toLowerAscii in Extensions:
        let date = try: getLastModificationTime(path).format("yyyy-MM-dd HH:mm") except OSError: ""
        if date.len > 0: result.add Row(kind: rkFile, name: name, path: path, note: date)
  result.sort(byName)

proc newName(typed: string): string =
  ## The R file that `typed` would make; "" if it is no file name.
  let s = typed.strip
  if s.len > 0 and isValidFilename(s) and not s.startsWith("."):
    result = if splitFile(s).ext.toLowerAscii in Extensions: s else: s & ".R"

proc refilter(c: var Chooser) =
  let part = unicode.toLower(c.filter.strip)
  c.rows = @[]
  (c.row, c.top) = (0, 0)
  var inside: seq[Row]                       # names that begin with it come first
  for r in c.all:
    let at = unicode.toLower(r.name).find(part)
    if at == 0 or part.len == 0: c.rows.add r
    elif at > 0: inside.add r
  c.rows.add inside
  if c.file.len == 0 and c.folder.len > 0:
    let name = newName(c.filter)
    if name.len > 0 and not fileExists(c.folder / name) and not dirExists(c.folder / c.filter.strip):
      c.rows.add Row(kind: rkNew, name: name, path: c.folder / name, note: "new file")

proc refuse*(c: var Chooser; msg: string) =
  ## The choice did not work out: say why, and go on choosing.
  c.choice = none(Choice)
  c.msg = msg

proc enter(c: var Chooser; folder: string; select = "") =
  try:
    c.all = listing(folder)
    (c.folder, c.file, c.filter, c.msg) = (folder, "", "", "")
    c.refilter()
    for i, r in c.rows:
      if r.path == select: c.row = i
  except OSError: c.msg = "cannot read the folder " & folder

proc up(c: var Chooser) =
  ## Out of the lists of a file, or to the folder above.
  if c.file.len > 0: c.enter(c.folder, c.file)
  elif c.folder.len > 0:
    let above = parentDir(c.folder)
    if above.len > 0 and above != c.folder: c.enter(above, c.folder)
    elif defined(windows): c.enter("", c.folder)

proc openFile(c: var Chooser; file: string) =
  ## Straight to its path list, or a page with all of them.
  let text = try: readFile(file)
             except IOError:
               c.msg = "cannot read " & extractFilename(file)
               return
  let lists = readSource(text).lists
  if lists.len == 1: c.choice = some((file, lists[0].name, lists[0].line))
  elif text.strip.len == 0: c.choice = some((file, "", 0))
  elif lists.len == 0: c.msg = extractFilename(file) & " has no list of umxPath() or mxPath() calls"
  else:
    c.all = @[]
    for l in lists:
      let note = if l.issues.len > 0: "not fully readable" else: $settled(l.arrows).len & " arrows"
      c.all.add Row(kind: rkList, name: l.name, path: file, line: l.line, note: "line " & $l.line & "  ·  " & note)
    (c.file, c.filter, c.msg) = (file, "", "")
    c.refilter()

proc open(c: var Chooser) =
  ## The selected row.
  c.msg = ""
  let typed = expandTilde(c.filter.strip)
  if c.file.len == 0 and isAbsolute(typed) and fileExists(typed): c.openFile(typed)
  elif c.row < c.rows.len:
    let r = c.rows[c.row]
    case r.kind
    of rkFolder: c.enter(r.path)
    of rkFile: c.openFile(r.path)
    of rkNew: c.choice = some((r.path, "", 0))
    of rkList: c.choice = some((r.path, r.name, r.line))
  elif c.filter.len > 0: c.msg = "nothing here is called " & c.filter

proc startFolder(): string =
  ## Started by a double-click, a program runs in the root folder or in its
  ## own; the user's documents are a better place to begin.
  result = getCurrentDir()
  if result == getAppDir() or result.isRootDir:
    result = getHomeDir().strip(leading = false, chars = {DirSep, AltSep})
    if dirExists(result / "Documents"): result = result / "Documents"

proc openChooser*(at = ""; canCancel = false): Chooser =
  ## At a folder, or at the path lists of a file.
  result.canCancel = canCancel
  let path = if at.len > 0: normalizedPath(absolutePath(at)) else: startFolder()
  if fileExists(path):
    result.enter(parentDir(path), path)
    result.openFile(path)
  else: result.enter(path)

proc cancel(c: var Chooser) =
  if c.canCancel: c.cancelled = true

# -- events -------------------------------------------------------------------------

proc visible(c: Chooser): int = max(1, int((c.h - ListY - FootH) / RowH))

proc select(c: var Chooser; row: int) =
  c.row = clamp(row, 0, max(0, c.rows.high))
  c.top = clamp(c.top, c.row - c.visible + 1, c.row)
  c.top = max(0, c.top)

proc resize*(c: var Chooser; w, h: float) =
  (c.w, c.h) = (w, h)
  c.select(c.row)

proc buttons(c: Chooser): seq[Button] =
  let y = c.h - FootH + 14
  result.add (Margin, 52.0, Margin + 50, 78.0, (if c.file.len > 0: "Back" else: "Up"), "up", false)
  if c.file.len == 0: result.add (Margin + 54, 52.0, Margin + 114, 78.0, "Home", "home", false)
  result.add (c.w - Margin - 90, y, c.w - Margin, y + 30, "Open", "open", true)
  if c.canCancel: result.add (c.w - Margin - 184, y, c.w - Margin - 94, y + 30, "Cancel", "cancel", false)

proc mouseDown*(c: var Chooser; p: Pt; double = false) =
  for b in c.buttons:
    if b.hit(p):
      case b.act
      of "up": c.up()
      of "home": c.enter(getHomeDir().strip(leading = false, chars = {DirSep, AltSep}))
      of "open": c.open()
      else: c.cancel()
      return
  let row = c.top + int((p.y - ListY) / RowH)
  if p.y >= ListY and p.y < ListY + float(c.visible) * RowH and p.x >= Margin and p.x <= c.w - Margin and row < c.rows.len:
    c.msg = ""
    c.row = row
    if double: c.open()

proc scroll*(c: var Chooser; steps: float) =
  ## The rows move, the selection stays.
  let by = int(steps * 3)
  c.top = clamp(c.top + (if by == 0: cmp(steps, 0.0) else: by), 0, max(0, c.rows.len - c.visible))

proc typed*(c: var Chooser; s: string) =
  for r in s.runes:
    if r.int32 >= 32 and r.int32 != 127: c.filter.add $r
  c.msg = ""
  let path = expandTilde(c.filter)                 # a whole path may be typed too
  if c.file.len == 0 and path.len > 1 and path[^1] in {DirSep, AltSep} and isAbsolute(path) and dirExists(path):
    c.enter(normalizedPath(path))
  else: c.refilter()

proc key*(c: var Chooser; name: string) =
  ## `name` in lower case, as for the canvas.
  case name
  of "enter": c.open()
  of "up": c.select(c.row - 1)
  of "down": c.select(c.row + 1)
  of "pageup": c.select(c.row - c.visible)
  of "pagedown": c.select(c.row + c.visible)
  of "home": c.select(0)
  of "end": c.select(c.rows.high)
  of "backspace":
    if c.filter.len == 0: c.up()
    else:
      c.filter = runeSubStr(c.filter, 0, c.filter.runeLen - 1)
      c.msg = ""
      c.refilter()
  of "escape":
    if c.filter.len > 0:
      c.filter = ""
      c.refilter()
    elif c.file.len > 0: c.up()
    else: c.cancel()
  else: discard

# -- painting -----------------------------------------------------------------------

proc shapes*(c: Chooser): seq[Shape] =
  let right = c.w - Margin
  result.add box(0, 0, c.w, c.h, "#f4f4f5")
  result.add write((if c.file.len > 0: "Which path list?" else: "Open a file"), Margin, 28, 18)
  let x = Margin + (if c.file.len > 0: 62.0 else: 126.0)
  let here = if c.file.len > 0: c.file elif c.folder.len > 0: c.folder else: "This computer"
  result.add write(clip(here, right - x, 13, keepEnd = true), x, 65, 13, "#606068")
  result.add box(Margin, 90, right, 118, "#ffffff", Accent, 2)
  if c.filter.len > 0:
    let text = clip(c.filter, right - Margin - 20, 13, keepEnd = true)
    result.add write(text, Margin + 8, 104, 13)
    let cx = Margin + 9 + textWidth(text, 13)
    result.add box(cx, 95, cx + 1.4, 113, Accent)
  else:
    result.add box(Margin + 7, 95, Margin + 8.4, 113, Accent)
    result.add write((if c.file.len > 0: "Type to search" else: "Type to search, or a name for a new file"), Margin + 13, 104, 13, "#909098")
  result.add box(Margin, ListY, right, ListY + float(c.visible) * RowH, "#ffffff", "#c4c4cc")
  for i in c.top ..< min(c.rows.len, c.top + c.visible):
    let r = c.rows[i]
    let y = ListY + float(i - c.top) * RowH
    let on = i == c.row
    if on: result.add box(Margin, y, right, y + RowH, Accent)
    if r.kind == rkFolder:
      result.add box(Margin + 10, y + 8, Margin + 17, y + 11, "#e0a93a")
      result.add box(Margin + 10, y + 10, Margin + 26, y + 21, "#e0a93a")
    let noteW = textWidth(r.note, 12)
    let name = if r.kind == rkNew: "Create " & r.name else: r.name
    result.add write(clip(name, right - Margin - 60 - noteW, 13), Margin + 34, y + RowH / 2, 13, (if on: "#ffffff" else: "#202020"))
    if r.note.len > 0: result.add write(r.note, right - 14 - noteW, y + RowH / 2, 12, (if on: "#ffffff" else: "#808088"))
  if c.rows.len == 0:
    let what = if c.filter.len > 0: "Nothing matches." else: "No folders and no .R, .org, .Rmd or .qmd files here."
    result.add write(what, Margin + 14, ListY + RowH / 2, 13, "#808088")
  if c.rows.len > c.visible:                            # how far down the rows in view are
    let full = float(c.visible) * RowH
    let (a, b) = (float(c.top) / float(c.rows.len), float(c.top + c.visible) / float(c.rows.len))
    result.add box(right - 5, ListY + a * full, right - 1, ListY + min(1.0, b) * full, "#b0b0b8")
  if c.msg.len > 0: result.add write(clip(c.msg, right - Margin - 200, 13), Margin, c.h - FootH + 29, 13, "#a03000")
  for b in c.buttons: result.add b.shapes
