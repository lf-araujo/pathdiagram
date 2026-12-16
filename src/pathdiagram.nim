## pathdiagram -- draws umxPath()/mxPath() lists, and writes them back flat.
import std/[os, parseopt, strutils]
import umxpaths/[pathlists, rparse, arrows, flat, drawing, render, canvas, window]

const
  Version = "0.1.0"
  Help = """pathdiagram """ & Version & """: path diagrams from umxPath() / mxPath() lists

  pathdiagram                         open the canvas and choose a file there
  pathdiagram model.R                 open the list on the canvas; a new file
                                      starts an empty one (also: edit model.R)
  pathdiagram model.R figure.png      draw the list (.png or .svg)
  pathdiagram notebook.org fig.svg --list=paths --line=120
  pathdiagram model.R --lists         the path lists in the file
  pathdiagram model.R --flat          the list as flat one-arrow umxPath() calls
  pathdiagram model.R --arrows        the arrows as a tab-separated table
  pathdiagram model.R --place         write every variable's position into the
                                      file, as `#@ place` comments to edit

  --list=NAME     which list, when there are several
  --line=N        the list at (or just above) line N
  --show=WHAT     text on the arrows: auto, labels, values, both, none
  --no-means, --no-variances
  --scale=N       pixels per unit for .png (default 2)
  --partial       go on when some of the paths cannot be read

model.R may be - for standard input. Files: .R, .org, .Rmd."""

proc die(msg: string) {.noreturn.} =
  stderr.writeLine "pathdiagram: " & msg
  quit 1

proc leaveConsole() =
  ## Started by a double-click, Windows opens a console just for us: close it.
  when defined(windows):
    proc processList(ids: ptr uint32; n: uint32): uint32 {.importc: "GetConsoleProcessList", stdcall, dynlib: "kernel32".}
    proc freeConsole(): int32 {.importc: "FreeConsole", stdcall, dynlib: "kernel32", discardable.}
    var id: uint32
    if processList(addr id, 1) == 1: freeConsole()

proc onCanvas(file, name: string; line: int; opt: Options) =
  ## Without a file, for a folder or for a file with several lists, the window
  ## starts by asking which.
  var c =
    if file.len == 0 or dirExists(file): chooseFile(file, opt)
    elif name.len == 0 and line == 0 and fileExists(file) and readSource(readFile(file)).lists.len > 1: chooseFile(file, opt)
    else: openCanvas(absolutePath(file), name, line, opt)
  leaveConsole()
  c.edit()

proc main() =
  var files: seq[string]
  var name, action = ""
  var line = 0
  var scale = 2.0
  var partial = false
  var opt = defaultOptions()
  for kind, key, val in getopt(longNoVal = @["lists", "flat", "arrows", "place", "partial", "no-means", "no-variances",
                                             "help", "version"], shortNoVal = {'h'}):
    case kind
    of cmdArgument: files.add key
    of cmdShortOption, cmdLongOption:
      try:
        case key
        of "": files.add "-"
        of "lists", "flat", "arrows", "place": action = key
        of "list": name = val
        of "line": line = parseInt(val)
        of "scale": scale = parseFloat(val)
        of "show": opt.show = parseEnum[Show](val)
        of "partial": partial = true
        of "no-means": opt.means = false
        of "no-variances": opt.variances = false
        of "h", "help": (echo Help; quit 0)
        of "version": (echo Version; quit 0)
        else: die("unknown option --" & key)
      except ValueError: die("cannot read --" & key & "=" & val)
    of cmdEnd: discard
  if action.len == 0 and (files.len < 2 and "-" notin files or files[0] == "edit"):
    if files.len > 0 and files[0] == "edit": files.delete(0)
    if files.len > 1: die("name one file to edit")
    try: onCanvas((if files.len > 0: files[0] else: ""), name, line, opt)
    except CatchableError as e: die(e.msg)
    return
  if files.len == 0: die("name a file")
  let text = try: (if files[0] == "-": stdin.readAll else: readFile(files[0]))
             except IOError: die("cannot read " & files[0])
  let src = readSource(text)
  if action == "lists":
    for l in src.lists:
      echo l.name, "\tline ", l.line, "\t", settled(l.arrows).len, " arrows",
        (if l.issues.len > 0: "\tnot fully readable" else: "")
    return
  try:
    let l = src.pick(name, line)
    for i in l.issues: stderr.writeLine "line " & $lineOf(text, i.at) & ": " & i.msg
    if l.issues.len > 0 and not partial: die(l.name & " is not complete (use --partial to go on without those paths)")
    case action
    of "flat": stdout.write flatList(l.arrows, l.name)
    of "arrows": stdout.write arrowTable(l.arrows)
    of "place":
      let edited = src.withPlaces(l, draw(l, opt, textWidth).places)
      if files[0] == "-": stdout.write edited else: writeFile(files[0], edited)
    else:
      if files.len < 2: die("name a picture to draw, e.g. figure.png")
      let dir = parentDir(files[1])
      if dir.len > 0: createDir(dir)
      draw(l, opt, textWidth).save(files[1], scale)
  except CatchableError as e: die(e.msg)

main()
