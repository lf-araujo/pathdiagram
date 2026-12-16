## The drawing canvas without its window: what is open, what is selected, and
## what each press, drag, key and typed letter does. The window (window.nim)
## only feeds it events and shows the image it paints, so tests can drive it
## the same way.
import std/[os, strutils, math, tables, sets, options, sequtils]
import pixie
import arrows, pathlists, values, drawing, render, edits, widgets, chooser

type
  Tool* = enum tlSelect, tlPath, tlCov, tlLatent, tlObserved, tlDef
  Drag = enum dgNone, dgMove, dgPan, dgBand, dgLink
  FieldKind = enum fkName, fkLabel, fkValue, fkLower, fkUpper
  Field = object
    kind: FieldKind
    text: string
    caret: int
  Question* = enum quNone, quClose, quOpen ## asked over the canvas
  Canvas* = object
    file*: string
    m*: Model
    d*: Drawing
    opt*: Options
    onDisk: string                         ## the file as last read or written
    undo, redo: seq[string]
    pos: OrderedTable[string, (float, float)]  ## where the variables are, also mid-drag
    w*, h*: float                          ## the window, in points
    zoom*: float
    pan*: Pt                               ## the model point at the window's top left
    tool*: Tool
    picked*: HashSet[string]               ## selected variables
    arrow*: Option[Key]                    ## or the selected arrow
    fields: seq[Field]                     ## what the panel edits
    focus*: int                            ## the field typed into; -1: none
    drag: Drag
    start, last, mouse: Pt                 ## in points
    moved: bool
    link: string                           ## where the new arrow starts
    msg*: string
    question*: Question
    choosing*: bool                        ## the open-file page is showing instead
    chooser*: Chooser
    overwrite: bool                        ## saving over a file changed elsewhere was confirmed
    done*: bool                            ## close the window
    stale*: bool                           ## needs painting

const
  BarH = 40.0
  StatusH = 26.0
  PanelW = 224.0
  Grid = 10.0
  Tools = [tlSelect: ("Select", "S"), tlPath: ("Path", "P"), tlCov: ("Covariance", "C"), tlLatent: ("Latent", "L"),
           tlObserved: ("Observed", "O"), tlDef: ("Definition", "D")]
  Hints = [tlSelect: "Drag to move, drag on empty space to select several. Double-click an arrow to edit it.",
           tlPath: "Drag from one variable to another to draw a path; from the triangle for a mean.",
           tlCov: "Drag between two variables for a covariance; click one for its variance.",
           tlLatent: "Click where the latent variable goes.", tlObserved: "Click where the observed variable goes.",
           tlDef: "Click where the definition variable goes."]

# -- the document ---------------------------------------------------------------

proc dirty*(c: Canvas): bool = c.m.text != c.onDisk

proc redraw(c: var Canvas) =
  var l = c.m.list
  for id, p in c.pos: l.places[id] = p
  c.d = draw(l, c.opt, textWidth)
  c.stale = true

proc num(x: float): string = (if classify(x) == fcNan: "" else: fmtNum(x))

proc fillFields(c: var Canvas) =
  ## The panel follows the selection.
  c.fields = @[]
  c.focus = -1
  if c.arrow.isSome:
    let a = c.m.find(c.arrow.get)
    if a.isNone: c.arrow = none(Key)
    else:
      for (k, s) in [(fkLabel, a.get.label), (fkValue, num(a.get.value)), (fkLower, num(a.get.lbound)), (fkUpper, num(a.get.ubound))]:
        c.fields.add Field(kind: k, text: s, caret: s.len)
  elif c.picked.len == 1:
    let id = toSeq(c.picked)[0]
    if id != "one": c.fields.add Field(kind: fkName, text: id, caret: id.len)

proc show(c: var Canvas; m: Model) =
  ## `m` becomes what is on the canvas.
  c.m = m
  c.pos = m.list.places
  c.redraw()
  let ids = c.d.vars.mapIt(it.id).toHashSet
  c.picked = c.picked * ids
  c.fillFields()

proc change(c: var Canvas; m: Model; placed = initOrderedTable[string, (float, float)]()) =
  ## An edit: undoable, with every position written, so that nothing the user
  ## is not moving moves.
  var pos = c.m.list.places                    # also those not drawn now, such as hidden means
  for id, p in c.d.places: pos[id] = p
  for id, p in placed: pos[id] = p
  let known = m.variables
  var keep: OrderedTable[string, (float, float)]
  for id, p in pos:
    if id == "one" or id in known: keep[id] = p
  var next = m.setPlaces(keep)
  # A square or circle that was only a guess stays what it was: say it.
  var was: Table[string, VarKind]
  for v in c.d.vars: was[v.id] = v.kind
  var observed, latent: HashSet[string]
  let stated = next.list.observed + next.list.latent
  for v in draw(next.list, c.opt, textWidth).vars:
    if v.id notin stated and v.kind != was.getOrDefault(v.id, v.kind):
      if was[v.id] == vkObserved: observed.incl v.id
      elif was[v.id] == vkLatent: latent.incl v.id
  if observed.len + latent.len > 0: next = next.setObserved(observed, latent)
  if next.text != c.m.text:
    c.undo.add c.m.text
    c.redo = @[]
  c.msg = ""
  c.overwrite = false
  c.show(next)

template attempt(c: var Canvas; body: untyped) =
  try: body
  except EditError as e:
    c.msg = e.msg
    c.fillFields()
    c.redraw()

proc timeTravel(c: var Canvas; back: bool) =
  template here: untyped = (if back: c.undo else: c.redo)
  if here.len == 0: c.msg = if back: "nothing to undo" else: "nothing to redo"
  else:
    let text = here[^1]
    if back: (c.redo.add c.m.text; c.undo.setLen c.undo.len - 1)
    else: (c.undo.add c.m.text; c.redo.setLen c.redo.len - 1)
    c.msg = ""
    c.show(c.m.reread(text))
  c.stale = true

proc save*(c: var Canvas): bool =
  ## Write the file, unless it changed elsewhere since it was read.
  let now = if fileExists(c.file): readFile(c.file) else: ""
  if now != c.onDisk and not c.overwrite:
    c.msg = "The file was changed elsewhere. Ctrl+S again writes over it, Ctrl+R reads it anew."
    c.overwrite = true
  else:
    try:
      writeFile(c.file, c.m.text)
      c.onDisk = c.m.text
      c.overwrite = false
      c.msg = "saved " & extractFilename(c.file)
      result = true
    except IOError: c.msg = "cannot write " & c.file
  c.stale = true

proc reload*(c: var Canvas) =
  let text = try: readFile(c.file)
             except IOError:
               c.msg = "cannot read " & c.file
               c.stale = true
               return
  c.attempt:
    c.show(c.m.reread(text))
    c.onDisk = text
    c.undo = @[]
    c.redo = @[]
    c.msg = "read " & extractFilename(c.file) & " again"

proc watch*(c: var Canvas) =
  ## Called now and then: an edit made in the editor shows up here, as long as
  ## there is nothing unsaved to lose and no edit is under way.
  if not c.choosing and not c.dirty and c.drag == dgNone and c.focus < 0 and fileExists(c.file):
    let text = try: readFile(c.file) except IOError: c.onDisk
    if text != c.onDisk: c.reload()

# -- places on the screen --------------------------------------------------------

proc toModel(c: Canvas; p: Pt): Pt = (c.pan.x + p.x / c.zoom, c.pan.y + p.y / c.zoom)
proc toScreen*(c: Canvas; p: Pt): Pt = ((p.x - c.pan.x) * c.zoom, (p.y - c.pan.y) * c.zoom)

proc panelOpen(c: Canvas): bool = c.arrow.isSome or c.picked.len > 0
proc viewW(c: Canvas): float = (if c.panelOpen: c.w - PanelW else: c.w)

proc fit*(c: var Canvas) =
  ## Everything in view, never larger than life.
  let (w, h) = (max(60.0, c.d.x1 - c.d.x0 + 60), max(60.0, c.d.y1 - c.d.y0 + 60))
  if c.d.vars.len == 0:
    c.zoom = 1
    c.pan = (0.0, -BarH)
  else:
    let (vw, vh) = (max(100.0, c.viewW), max(100.0, c.h - BarH - StatusH))
    c.zoom = clamp(min(vw / w, vh / h), 0.15, 1.25)
    c.pan = ((c.d.x0 + c.d.x1) / 2 - vw / 2 / c.zoom, (c.d.y0 + c.d.y1) / 2 - (BarH + vh / 2) / c.zoom)
  c.stale = true

proc varAt(c: Canvas; p: Pt): string =
  let q = c.toModel(p)
  for v in c.d.vars:
    if abs(q.x - v.x) <= v.w / 2 + 2 and abs(q.y - v.y) <= v.h / 2 + 2: result = v.id

proc edgeAt(c: Canvas; p: Pt): Option[Key] =
  let q = c.toModel(p)
  var best = 7.0 / c.zoom
  for e in c.d.edges:
    if e.text.len > 0 and q.x >= e.tag.x0 and q.x <= e.tag.x1 and q.y >= e.tag.y0 and q.y <= e.tag.y1: return some(key(e.arrow))
  for e in c.d.edges:
    if e.pts.len == 4:
      var prev = e.pts[0]
      for i in 1 .. 24:
        let b = bez(e.pts, float(i) / 24)
        let (dx, dy) = (b.x - prev.x, b.y - prev.y)
        let t = clamp(((q.x - prev.x) * dx + (q.y - prev.y) * dy) / max(1e-9, dx * dx + dy * dy), 0.0, 1.0)
        let dist = hypot(q.x - prev.x - t * dx, q.y - prev.y - t * dy)
        if dist < best: (best, result) = (dist, some(key(e.arrow)))
        prev = b

proc selectedArrow(c: Canvas): Arrow = c.m.find(c.arrow.get).get

# -- buttons and fields -------------------------------------------------------------

proc buttons(c: Canvas): seq[Button] =
  var x = 8.0
  proc add(r: var seq[Button]; caption, act: string; on = false) =
    let w = textWidth(caption, 13) + 18
    r.add (x, 6.0, x + w, BarH - 6, caption, act, on)
    x += w + 4
  result.add("Open", "open")
  x += 14
  for t in Tool: result.add(Tools[t][0], "tool " & $ord(t), c.tool == t)
  x += 14
  result.add("Undo", "undo")
  result.add("Redo", "redo")
  result.add("Fit", "fit")
  result.add("Text: " & $c.opt.show, "show")
  result.add("Means", "means", c.opt.means)
  x += 14
  result.add(if c.dirty: "Save *" else: "Save", "save")
  if c.question != quNone:
    let (cx, cy) = (c.w / 2, c.h / 2)
    result.add (cx - 150, cy + 8, cx - 60, cy + 38, "Save", "close save", true)
    result.add (cx - 50, cy + 8, cx + 50, cy + 38, "Don't save", "close drop", false)
    result.add (cx + 60, cy + 8, cx + 150, cy + 38, "Cancel", "close cancel", false)
  elif c.panelOpen:
    let x0 = c.w - PanelW + 14
    if c.arrow.isSome:
      let free = c.selectedArrow.free
      result.add (x0, 296.0, x0 + 94, 322.0, "Free", "free on", free)
      result.add (x0 + 100, 296.0, x0 + 194, 322.0, "Fixed", "free off", not free)
    else:
      let known = c.d.vars.filterIt(it.id in c.picked and it.kind in {vkObserved, vkLatent})
      if known.len > 0:
        result.add (x0, 136.0, x0 + 94, 162.0, "Observed", "kind observed", known.allIt(it.kind == vkObserved))
        result.add (x0 + 100, 136.0, x0 + 194, 162.0, "Latent", "kind latent", known.allIt(it.kind == vkLatent))
    result.add (x0, c.h - StatusH - 40, x0 + 194, c.h - StatusH - 14, "Delete", "delete", false)

proc fieldBox(c: Canvas; i: int): Box =
  let x0 = c.w - PanelW + 14
  (x0, BarH + 56 + 48 * float(i), x0 + 194, BarH + 80 + 48 * float(i))

proc parseField(f: Field): float =
  let s = f.text.strip
  if s.len == 0: return NaN
  try: parseFloat(s)
  except ValueError: raise newException(EditError, "'" & s & "' is not a number")

proc commit*(c: var Canvas) =
  ## What was typed into the panel goes into the model.
  if c.fields.len == 0: return
  if c.fields[0].kind == fkName:
    let id = toSeq(c.picked)[0]
    var to = c.fields[0].text.strip
    if id.startsWith("def_") and to.len > 0 and not to.startsWith("def_"): to = "def_" & to
    if to.len == 0: c.fillFields()             # left empty: the name it has stays
    elif to != id:
      c.attempt:
        let m = c.m.rename(id, to)
        var pos: OrderedTable[string, (float, float)]
        if id in c.d.places: pos[to] = c.d.places[id]
        c.picked = [to].toHashSet
        c.change(m, pos)
  elif c.arrow.isSome:
    let old = c.selectedArrow
    c.attempt:
      var a = old
      a.label = c.fields[0].text.strip
      a.value = parseField(c.fields[1])
      a.lbound = parseField(c.fields[2])
      a.ubound = parseField(c.fields[3])
      if '"' in a.label or '\\' in a.label: raise newException(EditError, "a label has no quotes or backslashes")
      if a.label.startsWith("data."): a.free = false     # a definition variable is data, not a parameter
      if a.label != old.label or num(a.value) != num(old.value) or num(a.lbound) != num(old.lbound) or num(a.ubound) != num(old.ubound):
        c.change(c.m.setArrow(c.arrow.get, a))

proc focusField(c: var Canvas; i: int) =
  c.focus = i
  if i >= 0 and i < c.fields.len: c.fields[i].caret = c.fields[i].text.len
  c.stale = true

proc remove(c: var Canvas) =
  c.attempt:
    if c.arrow.isSome:
      let k = c.arrow.get
      c.arrow = none(Key)
      c.change(c.m.deleteArrows([k].toHashSet))
    elif c.picked.len > 0:
      let ids = c.picked - ["one"].toHashSet
      if ids.len == 0: raise newException(EditError, "to remove a mean, select its arrow")
      c.picked.clear()
      c.change(c.m.deleteVariables(ids))

proc requestClose*(c: var Canvas) =
  c.commit()
  c.choosing = false                           # what is unsaved is under that page
  if c.dirty: c.question = quClose else: c.done = true
  c.stale = true

proc browse(c: var Canvas) =
  c.chooser = openChooser(parentDir(absolutePath(c.file)), canCancel = true)
  c.chooser.resize(c.w, c.h)
  c.choosing = true

proc requestOpen*(c: var Canvas) =
  ## The open-file page. What is unsaved stays until another file is opened.
  c.commit()
  if c.dirty: c.question = quOpen else: c.browse()
  c.stale = true

proc press(c: var Canvas; act: string) =
  let w = act.split(' ')
  case w[0]
  of "tool": c.tool = Tool(parseInt(w[1]))
  of "undo": c.timeTravel(back = true)
  of "redo": c.timeTravel(back = false)
  of "fit": c.fit()
  of "show":
    c.opt.show = (if c.opt.show == high(Show): low(Show) else: succ(c.opt.show))
    c.redraw()
  of "means":
    c.opt.means = not c.opt.means
    c.redraw()
  of "save": discard c.save()
  of "delete": c.remove()
  of "free":
    var a = c.selectedArrow
    a.free = w[1] == "on"
    if not a.free and classify(a.value) == fcNan: a.value = 1
    if a.free and a.label.startsWith("data."): a.label = ""
    c.attempt: c.change(c.m.setArrow(c.arrow.get, a))
  of "kind":
    let none = initHashSet[string]()
    c.attempt: c.change(if w[1] == "observed": c.m.setObserved(c.picked, none) else: c.m.setObserved(none, c.picked))
  of "open": c.requestOpen()
  of "close":
    let asked = c.question
    c.question = quNone
    if w[1] == "drop" or (w[1] == "save" and c.save()):
      if asked == quOpen: c.browse() else: c.done = true
  else: discard
  c.stale = true

proc resize*(c: var Canvas; w, h: float) =
  let first = c.w == 0
  (c.w, c.h) = (w, h)
  if c.choosing: c.chooser.resize(w, h)
  if first: c.fit()
  c.stale = true

# -- opening ---------------------------------------------------------------------------

proc openCanvas*(file: string; name = ""; line = 0; opt = defaultOptions()): Canvas =
  ## A file that does not exist yet starts as an empty list.
  result = Canvas(file: file, opt: opt, zoom: 1, focus: -1)
  var text = if fileExists(file): readFile(file) else: ""
  result.onDisk = text
  var name = name
  if text.strip.len == 0:
    if name.len == 0: name = "paths"
    text = name & " <- c()\n"
    case splitFile(file).ext.toLowerAscii
    of ".org": text = "#+begin_src R\n" & text & "#+end_src\n"
    of ".rmd", ".qmd": text = "```{r}\n" & text & "```\n"
    else: discard
  result.show(openModel(text, name, line))

proc chooseFile*(at: string; opt = defaultOptions()): Canvas =
  ## Nothing open yet: the open-file page, at a folder or at a file's lists.
  Canvas(opt: opt, zoom: 1, focus: -1, choosing: true, chooser: openChooser(at, canCancel = false))

proc afterChoice(c: var Canvas) =
  ## What the open-file page decided, if it did.
  if c.chooser.cancelled: c.choosing = false
  elif c.chooser.choice.isSome:
    let pick = c.chooser.choice.get
    try:
      var next = openCanvas(pick.file, pick.name, pick.line, c.opt)
      next.resize(c.w, c.h)
      c = next
    except CatchableError as e: c.chooser.refuse(e.msg)
  c.stale = true

# -- drawing with the mouse -----------------------------------------------------------

proc connect(c: var Canvas; a, b: string; heads: int) =
  ## A new arrow; one that is there already is selected instead.
  c.attempt:
    if b == "one": raise newException(EditError, "nothing points at the constant")
    if a == "one" and heads == 2: raise newException(EditError, "the constant has no covariance")
    let self = a == b
    var arrow = Arrow(frm: a, to: b, heads: (if self: 2 else: heads), free: true, value: NaN, lbound: NaN, ubound: NaN)
    if self: (arrow.value, arrow.lbound) = (1.0, 0.0)
    let old = c.m.find(key(arrow))
    c.picked.clear()
    c.arrow = some(key(arrow))
    if old.isNone: c.change(c.m.addArrow(arrow))
    elif not old.get.free and old.get.label.len == 0 and (old.get.value == 0 or classify(old.get.value) == fcNan):
      c.change(c.m.setArrow(key(arrow), arrow))      # fixed at 0, so not drawn: now it is
    else: c.msg = "that arrow is already there"
    c.fillFields()

proc newVariable(c: var Canvas; at: Pt) =
  ## With a free name, selected, and its name ready to be typed over.
  let stem = case c.tool
             of tlObserved: "X"
             of tlDef: "def_cov"
             else: "F"
  var n = 1
  while stem & $n in c.m.variables: inc n
  let id = stem & $n
  let q = c.toModel(at)
  c.attempt:
    let m = case c.tool
            of tlObserved: c.m.addVariable(id, observed = true)
            of tlDef: c.m.addDefinition(id[4 .. ^1])
            else: c.m.addVariable(id)
    c.arrow = none(Key)
    c.picked = [id].toHashSet
    c.change(m, {id: (round(q.x / Grid) * Grid, round(q.y / Grid) * Grid)}.toOrderedTable)
    c.tool = tlSelect
    c.focusField(0)
    if c.fields.len > 0: (c.fields[0].text, c.fields[0].caret) = ("", 0)
    c.msg = "type a name for " & id & " and press Enter"

proc mouseDown*(c: var Canvas; p: Pt; shift = false, double = false, pan = false) =
  if c.choosing:
    if not pan: c.chooser.mouseDown(p, double)
    c.afterChoice()
    return
  (c.start, c.last, c.mouse, c.moved) = (p, p, p, false)
  c.stale = true
  for b in c.buttons:
    if p.x >= b.x0 and p.x <= b.x1 and p.y >= b.y0 and p.y <= b.y1 and (c.question == quNone or b.act.startsWith("close")):
      if c.focus >= 0:
        c.commit()
        c.focus = -1
      c.press(b.act)
      return
  if c.question != quNone or p.y < BarH: return
  if c.panelOpen and p.x > c.viewW:
    for i in 0 ..< c.fields.len:
      let b = c.fieldBox(i)
      if p.x >= b.x0 and p.x <= b.x1 and p.y >= b.y0 and p.y <= b.y1:
        if c.focus != i:
          if c.focus >= 0: c.commit()
          c.focusField(i)
    return
  if c.focus >= 0:
    c.commit()
    c.focus = -1
  c.msg = ""
  let id = c.varAt(p)
  if pan: c.drag = dgPan
  elif c.tool in {tlLatent, tlObserved, tlDef}:
    if id.len == 0: c.newVariable(p)
    else: c.msg = "there is a variable here already"
  elif c.tool in {tlPath, tlCov}:
    if id.len > 0: (c.drag, c.link) = (dgLink, id)
  elif id.len > 0:
    c.arrow = none(Key)
    if shift:
      if id in c.picked: c.picked.excl id else: c.picked.incl id
    elif id notin c.picked: c.picked = [id].toHashSet
    c.fillFields()
    c.drag = dgMove
    if double and c.fields.len > 0: (c.drag = dgNone; c.focusField(0))
  else:
    let e = c.edgeAt(p)
    if e.isSome:
      c.picked.clear()
      c.arrow = e
      c.fillFields()
      if double: c.focusField(0)
    else:
      if not shift: c.picked.clear()
      c.arrow = none(Key)
      c.fillFields()
      c.drag = dgBand

proc mouseMove*(c: var Canvas; p: Pt) =
  let (dx, dy) = (p.x - c.last.x, p.y - c.last.y)
  c.mouse = p
  if hypot(p.x - c.start.x, p.y - c.start.y) > 3: c.moved = true
  case c.drag
  of dgNone: return
  of dgPan: c.pan = (c.pan.x - dx / c.zoom, c.pan.y - dy / c.zoom)
  of dgMove:
    if c.moved:
      for v in c.d.vars:
        if v.id in c.picked:
          c.pos[v.id] = (v.x + dx / c.zoom, v.y + dy / c.zoom)
        elif v.id notin c.pos: c.pos[v.id] = (v.x, v.y)
      c.redraw()
    else: return                                      # `last` waits too, so nothing is lost
  of dgBand, dgLink: discard
  c.last = p
  c.stale = true

proc mouseUp*(c: var Canvas; p: Pt) =
  c.mouseMove(p)
  let drag = c.drag
  c.drag = dgNone
  c.stale = true
  case drag
  of dgMove:
    if c.moved:
      var pos: OrderedTable[string, (float, float)]
      for v in c.d.vars:
        if v.id in c.picked: pos[v.id] = (round(v.x / Grid) * Grid, round(v.y / Grid) * Grid)
      c.attempt: c.change(c.m, pos)
  of dgBand:
    let (a, b) = (c.toModel(c.start), c.toModel(p))
    for v in c.d.vars:
      if v.x >= min(a.x, b.x) and v.x <= max(a.x, b.x) and v.y >= min(a.y, b.y) and v.y <= max(a.y, b.y): c.picked.incl v.id
    c.fillFields()
  of dgLink:
    let id = c.varAt(p)
    if id.len > 0 and (id != c.link or not c.moved or c.tool == tlCov): c.connect(c.link, id, (if c.tool == tlCov: 2 else: 1))
  else: discard

proc scroll*(c: var Canvas; p: Pt; steps: float) =
  ## Zoom about the pointer.
  if c.choosing:
    c.chooser.scroll(steps)
    c.afterChoice()
    return
  let q = c.toModel(p)
  c.zoom = clamp(c.zoom * pow(1.15, -steps), 0.15, 4.0)
  c.pan = (q.x - p.x / c.zoom, q.y - p.y / c.zoom)
  c.stale = true

# -- keys ----------------------------------------------------------------------------

proc typed*(c: var Canvas; s: string) =
  if c.choosing:
    c.chooser.typed(s)
    c.afterChoice()
    return
  if c.focus >= 0 and c.question == quNone:
    template f: untyped = c.fields[c.focus]
    for ch in s:
      if ch >= ' ' and ch != '\x7f':
        f.text.insert($ch, f.caret)
        inc f.caret
    c.stale = true

proc key*(c: var Canvas; name: string; ctrl = false, shift = false) =
  ## `name` in lower case: "a", "delete", "enter", "left", ...
  c.stale = true
  if c.choosing:
    if ctrl and name in ["w", "q"]: c.requestClose()
    elif not ctrl:
      c.chooser.key(name)
      c.afterChoice()
  elif c.question != quNone:
    case name
    of "enter": c.press("close save")
    of "escape": c.press("close cancel")
    else: discard
  elif ctrl:
    if name in ["s", "z", "y", "r"] and c.focus >= 0:
      c.commit()
      c.focus = -1
    case name
    of "s": discard c.save()
    of "z": c.timeTravel(back = not shift)
    of "y": c.timeTravel(back = false)
    of "r": c.reload()
    of "o": c.requestOpen()
    of "a":
      c.arrow = none(Key)
      c.picked = c.d.vars.mapIt(it.id).toHashSet
      c.fillFields()
    of "w", "q": c.requestClose()
    else: discard
  elif c.focus >= 0:
    template f: untyped = c.fields[c.focus]
    case name
    of "enter":
      c.commit()
      c.focus = -1
    of "escape": c.fillFields()
    of "tab":
      let i = c.focus
      c.commit()
      if c.fields.len > 0: c.focusField((i + (if shift: c.fields.len - 1 else: 1)) mod c.fields.len)
    of "backspace":
      if f.caret > 0:
        f.text.delete(f.caret - 1 .. f.caret - 1)
        dec f.caret
    of "delete":
      if f.caret < f.text.len: f.text.delete(f.caret .. f.caret)
    of "left": f.caret = max(0, f.caret - 1)
    of "right": f.caret = min(f.text.len, f.caret + 1)
    of "home": f.caret = 0
    of "end": f.caret = f.text.len
    else: discard
  else:
    case name
    of "delete", "backspace": c.remove()
    of "escape":
      c.tool = tlSelect
      c.drag = dgNone
      c.picked.clear()
      c.arrow = none(Key)
      c.fillFields()
    of "enter": (if c.fields.len > 0: c.focusField(0))
    of "f": c.fit()
    of "left", "right", "up", "down":
      if c.picked.len > 0:
        let s = if shift: 1.0 else: Grid
        let (dx, dy) = (case name
                        of "left": (-s, 0.0)
                        of "right": (s, 0.0)
                        of "up": (0.0, -s)
                        else: (0.0, s))
        var pos: OrderedTable[string, (float, float)]
        for v in c.d.vars:
          if v.id in c.picked: pos[v.id] = (v.x + dx, v.y + dy)
        c.attempt: c.change(c.m, pos)
    else:
      for t in Tool:
        if name == Tools[t][1].toLowerAscii: c.tool = t

# -- painting ---------------------------------------------------------------

proc panel(c: Canvas): seq[Shape] =
  let x0 = c.w - PanelW
  result.add box(x0, BarH, c.w, c.h - StatusH, "#f4f4f5", "#d0d0d4")
  let x = x0 + 14
  if c.arrow.isSome:
    let a = c.selectedArrow
    let title = if a.frm == "one": "mean of " & a.to
                elif a.heads == 1: a.frm & " → " & a.to
                elif a.frm == a.to: "variance of " & a.frm
                else: a.frm & " ↔ " & a.to
    result.add write(clip(title, 194, 14), x, BarH + 20, 14)
  elif c.picked.len == 1: result.add write((if "one" in c.picked: "the constant (means)" else: "Variable"), x, BarH + 20, 14)
  else: result.add write($c.picked.len & " variables", x, BarH + 20, 14)
  const names = [fkName: "Name", fkLabel: "Label", fkValue: "Start or fixed value", fkLower: "Lower bound", fkUpper: "Upper bound"]
  for i, f in c.fields:
    let b = c.fieldBox(i)
    result.add write(names[f.kind], x, b.y0 - 9, 11, "#606068")
    result.add box(b.x0, b.y0, b.x1, b.y1, "#ffffff", (if i == c.focus: Accent else: "#b8b8c0"), (if i == c.focus: 2.0 else: 1.0))
    var first = 0                                    # a long text scrolls with the caret
    while first < f.caret and textWidth(f.text[first ..< f.caret], 13) > 180: inc first
    result.add write(clip(f.text[first .. ^1], 184, 13), b.x0 + 6, (b.y0 + b.y1) / 2, 13)
    if i == c.focus:
      let cx = b.x0 + 6 + textWidth(f.text[first ..< f.caret], 13)
      result.add box(cx, b.y0 + 4, cx + 1.4, b.y1 - 4, Accent)

proc chrome(c: Canvas): seq[Shape] =
  result.add box(0, 0, c.w, BarH, "#ececee", "#d0d0d4")
  if c.panelOpen: result.add c.panel
  result.add box(0, c.h - StatusH, c.w, c.h, "#ececee", "#d0d0d4")
  let left = extractFilename(c.file) & "  ·  " & c.m.list.name & (if c.dirty: "  ·  not saved" else: "")
  result.add write(left, 10, c.h - StatusH / 2, 12, "#606068")
  let note = if c.msg.len > 0: c.msg else: Hints[c.tool]
  result.add write(clip(note, c.w - textWidth(left, 12) - 50, 12), 34 + textWidth(left, 12), c.h - StatusH / 2, 12,
                   (if c.msg.len > 0: "#a03000" else: "#606068"))
  if c.question != quNone:
    result.add box(c.w / 2 - 180, c.h / 2 - 60, c.w / 2 + 180, c.h / 2 + 56, "#ffffff", "#808088", 1.5)
    let q = "Save the changes to " & extractFilename(c.file) & "?"
    result.add Shape(kind: skText, pts: @[(c.w / 2, c.h / 2 - 26)], text: clip(q, 340, 14), size: 14, fill: "#202020")
  for b in c.buttons: result.add b.shapes

proc marks(c: Canvas): seq[Shape] =
  ## Selection, the arrow being drawn and the selection box, in points.
  for v in c.d.vars:
    if v.id in c.picked or (c.drag == dgLink and (v.id == c.link or v.id == c.varAt(c.mouse))):
      let (a, b) = (c.toScreen((v.x - v.w / 2, v.y - v.h / 2)), c.toScreen((v.x + v.w / 2, v.y + v.h / 2)))
      result.add box(a.x - 5, a.y - 5, b.x + 5, b.y + 5, "", Accent, 1.6)
  for e in c.d.edges:
    if c.arrow.isSome and key(e.arrow) == c.arrow.get and e.pts.len == 4:
      result.add Shape(kind: skCurve, pts: e.pts.mapIt(c.toScreen(it)), stroke: Accent, width: 4)
  case c.drag
  of dgLink: result.add Shape(kind: skCurve, pts: @[c.start, c.start, c.mouse, c.mouse], stroke: Accent, width: 2)
  of dgBand: result.add box(min(c.start.x, c.mouse.x), min(c.start.y, c.mouse.y), max(c.start.x, c.mouse.x), max(c.start.y, c.mouse.y), "", Accent)
  else: discard

proc paint*(c: var Canvas; img: Image; scale: float) =
  ## The whole window into `img`, `scale` pixels to the point.
  img.fill(rgba(255, 255, 255, 255))
  let points = pixie.scale(vec2(scale.float32, scale.float32))
  if c.choosing:
    img.paint(c.chooser.shapes, points)
    c.stale = false
    return
  img.paint(c.d.shapes, points * pixie.scale(vec2(c.zoom.float32, c.zoom.float32)) * translate(vec2(-c.pan.x.float32, -c.pan.y.float32)))
  img.paint(c.marks, points)
  img.paint(c.chrome, points)
  c.stale = false
