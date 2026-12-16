## A path list as a drawing: where each variable goes and the shapes that make
## the picture, in RAM conventions. The shapes are plain data, so every output
## (SVG, PNG, later an editable canvas) shows the same thing.
import std/[strutils, math, tables, sets, algorithm, sequtils]
import arrows, pathlists, values

type
  Pt* = tuple[x, y: float]
  VarKind* = enum vkObserved, vkLatent, vkDef, vkOne
  Var* = ref object
    id*, caption*: string
    kind*: VarKind
    x*, y*, w*, h*: float                  ## centre and size
    rank, order: int
    placed*: bool
  EdgeKind = enum ekPath, ekCov, ekLoop
  Edge* = object
    a*, b*: Var
    arrow*: Arrow
    text*: string
    data*: bool                            ## the path's value is a definition variable
    kind: EdgeKind
    pts*: seq[Pt]                          ## its line, a cubic curve
    tag*: Box                              ## its label's patch
  Show* = enum shAuto = "auto", shLabels = "labels", shValues = "values", shBoth = "both", shNone = "none"
  Options* = object
    show*: Show
    means*, variances*: bool
  ShapeKind* = enum skEllipse, skPoly, skCurve, skText
  Shape* = object
    kind*: ShapeKind
    pts*: seq[Pt]                          ## polygon; curve: p0 c1 c2 p1; ellipse: centre, radii
    fill*, stroke*: string                 ## "#rrggbb" or ""
    width*, size*: float
    text*: string                          ## centred on pts[0]
  Drawing* = object
    vars*: seq[Var]
    edges*: seq[Edge]
    shapes*: seq[Shape]
    x0*, y0*, x1*, y1*: float
  Measure* = proc(text: string; size: float): float  ## text width
  Colours = tuple[fill, text, line: string]
  Box* = tuple[x0, y0, x1, y1: float]

const
  NodePx = 15.0
  LabelPx = 12.5
  RowGap = 150.0
  NodeGap = 42.0
  LineW = 1.8
  HeadLen = 11.0
  HeadHalf = 4.5
  Ink = "#202020"

func defaultOptions*(): Options = Options(show: shAuto, means: true, variances: true)

func coloursOf(v: Var): Colours =
  ## Hermine Maes's palette for the biometric factors (a1, c2, e3); the rest in greys.
  let s = v.id.toLowerAscii
  if v.kind == vkLatent and s.len >= 2 and s[1 .. ^1].allCharsInSet(Digits):
    case s[0]
    of 'a': return ("#c81900", "#ffffff", "#c81900")
    of 'c': return ("#1f5fbf", "#ffffff", "#1f5fbf")
    of 'd': return ("#2e8b57", "#ffffff", "#2e8b57")
    of 'e': return ("#ffc800", "#000000", "#d9a400")
    else: discard
  case v.kind
  of vkLatent: ("#f7f7f7", "#000000", "#303030")
  of vkObserved: ("#d4d4d4", "#000000", "#303030")
  of vkDef: ("#ffffff", "#000000", "#7a7a7a")
  of vkOne: ("#ffffff", "#e07000", "#e07000")

func isSet(x: float): bool = classify(x) != fcNan

func tellsNothing(a: Arrow): bool =
  ## A label that only repeats the path's ends (Onyx and umx make these:
  ## a1_to_X1, X1__X2, VAR_a1, const__X1), so `auto` leaves it out.
  let l = a.label.toLowerAscii
  if l.startsWith("var_") or l.startsWith("const__"): return true
  a.frm != a.to and a.frm.toLowerAscii in l and a.to.toLowerAscii in l

func shown(a: Arrow; s: Show): string =
  if a.label.startsWith("data."): return a.label[5 .. ^1]
  let val = if a.value.isSet: (if a.free: formatFloat(a.value, ffDecimal, 2) else: fmtNum(a.value)) else: ""
  case s
  of shNone: ""
  of shValues: val
  of shLabels: (if a.label.len > 0: a.label else: val)
  of shBoth:
    if a.label.len > 0 and val.len > 0: a.label & " = " & val else: a.label & val
  of shAuto:
    if not a.free: val
    elif a.label.len > 0 and not tellsNothing(a): a.label
    else: ""

# -- what is in the picture ----------------------------------------------------

proc build(l: PathList; o: Options; measure: Measure): Drawing =
  var byId: Table[string, Var]
  let model = settled(l.arrows)
  proc node(d: var Drawing; id: string): Var =
    if id notin byId:
      byId[id] = Var(id: id, caption: id, kind: vkLatent)
      d.vars.add byId[id]
    byId[id]
  var noVar, dataMean, hasIn, hasOut: HashSet[string]
  for a in model:
    if a.frm == "one":
      if a.label.startsWith("data."): dataMean.incl a.to
    elif a.frm == a.to:
      if a.heads == 2 and not a.free and (a.value == 0 or not a.value.isSet): noVar.incl a.frm
    elif a.heads == 1:
      hasIn.incl a.to
      hasOut.incl a.frm
  # A constant (variance 0) whose paths all carry data columns is only fastsem's
  # way to reach them: leave it out and draw what it feeds as definition variables.
  var carrier: HashSet[string]
  for a in model:
    if a.heads == 1 and a.frm in noVar and a.frm notin hasIn: carrier.incl a.frm
  for a in model:
    if a.heads == 1 and a.frm in carrier and not (a.label.startsWith("data.") and a.to in noVar): carrier.excl a.frm
  var column: Table[string, string]
  for a in model:
    if a.frm in carrier and a.frm != a.to: column[a.to] = a.label[5 .. ^1]
  for a in model:
    for id in [a.frm, a.to]:
      if id != "one" and id notin carrier: discard result.node(id)
  for v in result.vars:
    if v.id in noVar and (v.id in dataMean or v.id in column): v.kind = vkDef
    elif v.id in l.latent: v.kind = vkLatent
    elif v.id in l.observed: v.kind = vkObserved
    elif l.observed == l.saidObserved and v.id in hasIn and v.id notin hasOut: v.kind = vkObserved  # a guess
    if v.kind == vkDef and v.id.startsWith("def_"): v.caption = v.id[4 .. ^1]
    if v.id in column: v.caption = column[v.id]
  for a in model:
    let absent = not a.free and not a.label.startsWith("data.") and (a.value == 0 or not a.value.isSet)
    let kind = if a.heads == 1: ekPath elif a.frm == a.to: ekLoop else: ekCov
    let hidden = absent or a.frm in carrier or a.to in carrier or (a.frm == "one" and (not o.means or byId[a.to].kind == vkDef)) or
                 (kind == ekLoop and not o.variances) or (kind == ekPath and a.frm == a.to)
    if not hidden:
      if a.frm == "one" and "one" notin byId: result.node("one").kind = vkOne
      result.edges.add Edge(a: byId[a.frm], b: byId[a.to], arrow: a, text: shown(a, o.show), kind: kind,
                            data: a.label.startsWith("data."))
  for v in result.vars:
    if v.kind == vkOne: v.caption = "1"
    let tw = measure(v.caption, NodePx)
    case v.kind
    of vkLatent:
      v.w = max(50.0, tw + 20)
      v.h = min(v.w, 58.0)                       # long names: an ellipse, not a huge circle
    of vkObserved: (v.w, v.h) = (max(58.0, tw + 22), 42.0)
    of vkDef: (v.w, v.h) = (max(60.0, tw * 1.5 + 18), 44.0)
    of vkOne: (v.w, v.h) = (44.0, 40.0)
    if v.id in l.places:
      (v.x, v.y) = l.places[v.id]
      v.placed = true

# -- automatic places ------------------------------------------------------------

proc ranks(d: Drawing) =
  ## Rows from the one-headed paths: a variable sits below what points at it;
  ## what nothing points at (a1, e1) sits just above its first target.
  let paths = d.edges.filterIt(it.kind == ekPath and it.a.kind != vkOne)
  var target: HashSet[string]
  for e in paths: target.incl e.b.id
  for _ in 0 .. d.vars.len:
    var changed = false
    for e in paths:
      let need = (if e.a.id in target: e.a.rank + 1 else: 1)
      if e.b.rank < need and need <= d.vars.len:
        e.b.rank = need
        changed = true
    if not changed: break
  var best: Table[string, int]
  for e in paths:
    if e.a.id notin target: best[e.a.id] = min(best.getOrDefault(e.a.id, high(int)), e.b.rank - 1)
  for v in d.vars:
    if v.id in best: v.rank = best[v.id]
  var one = -1
  for e in d.edges:
    if e.a.kind == vkOne: one = max(one, e.b.rank)
  for v in d.vars:
    if v.kind == vkOne: v.rank = one + 1
  let low = d.vars.mapIt(it.rank).foldl(min(a, b), high(int))
  for v in d.vars: v.rank -= low

proc near(d: Drawing; v: Var): seq[Var] =
  for e in d.edges:
    if e.kind != ekLoop and e.a.kind != vkOne:
      if e.a == v: result.add e.b
      elif e.b == v: result.add e.a

proc spread(row: seq[Var]; want: seq[float]): seq[float] =
  ## As close to `want` as the order and the gaps between variables allow.
  proc gap(i: int): float = row[i - 1].w / 2 + NodeGap + row[i].w / 2
  var (l, r) = (want, want)
  for i in 1 ..< row.len: l[i] = max(l[i], l[i - 1] + gap(i))
  for i in countdown(row.len - 2, 0): r[i] = min(r[i], r[i + 1] - gap(i + 1))
  for i in 0 ..< row.len: result.add (l[i] + r[i]) / 2
  for i in 1 ..< row.len: result[i] = max(result[i], result[i - 1] + gap(i))

proc mean(xs: seq[float]): float = xs.foldl(a + b, 0.0) / float(max(1, xs.len))

proc arrange(d: var Drawing) =
  ranks(d)
  var rows = newSeq[seq[Var]](d.vars.mapIt(it.rank).foldl(max(a, b), 0) + 1)
  for v in d.vars: rows[v.rank].add v
  for row in rows:
    for i, v in row: v.order = i
  for _ in 0 ..< 10:                              # order: towards the neighbours in other rows
    for row in rows.mitems:
      var key: Table[string, float]
      for v in row:
        let other = d.near(v).filterIt(it.rank != v.rank)
        key[v.id] = if v.kind == vkOne: 1e9 elif other.len == 0: float(v.order)
                    else: mean(other.mapIt((float(it.order) + 0.5) / float(rows[it.rank].len))) * float(row.len) - 0.5
      row = row.sorted(proc(a, b: Var): int = cmp(key[a.id], key[b.id]))
      for i, v in row: v.order = i
  var auto: Table[string, Pt]
  for r, row in rows:
    var x = -(row.mapIt(it.w).foldl(a + b, 0.0) + NodeGap * float(max(0, row.len - 1))) / 2
    for v in row:
      auto[v.id] = (x + v.w / 2, float(r) * RowGap)
      x += v.w + NodeGap
  for _ in 0 ..< 16:
    for row in rows:
      if row.len > 0:
        var want: seq[float]
        for v in row:
          let other = d.near(v).filterIt(it.rank != v.rank)
          want.add (if other.len == 0: auto[v.id].x else: mean(other.mapIt(auto[it.id].x)))
        for i, x in spread(row, want): auto[row[i].id].x = x
  # variables already placed by hand stay; the rest keep their offset from them
  let fixed = d.vars.filterIt(it.placed)
  var (dx, dy) = (0.0, 0.0)
  if fixed.len > 0:
    dx = mean(fixed.mapIt(it.x - auto[it.id].x))
    dy = mean(fixed.mapIt(it.y - auto[it.id].y))
  else:
    dx = 80 - d.vars.mapIt(auto[it.id].x - it.w / 2).foldl(min(a, b), Inf)
    dy = 80
  for v in d.vars:
    if not v.placed: (v.x, v.y) = (round(auto[v.id].x + dx), round(auto[v.id].y + dy))
  if fixed.len > 0:                               # and find free room among them
    var there = fixed
    for v in d.vars:
      if not v.placed:
        while there.anyIt(abs(it.x - v.x) < (it.w + v.w) / 2 + 12 and abs(it.y - v.y) < (it.h + v.h) / 2 + 30): v.y += 20
        there.add v

# -- shapes ------------------------------------------------------------------------

func unit(dx, dy: float): Pt =
  let l = hypot(dx, dy)
  if l < 1e-9: (0.0, -1.0) else: (dx / l, dy / l)

func border*(v: Var; dx, dy: float): Pt =
  ## Where a ray from the centre towards (dx, dy) leaves the variable's outline.
  let u = unit(dx, dy)
  let s = case v.kind
          of vkLatent: 1 / hypot(u.x / (v.w / 2), u.y / (v.h / 2))
          of vkObserved: min((if abs(u.x) < 1e-9: Inf else: v.w / 2 / abs(u.x)),
                             (if abs(u.y) < 1e-9: Inf else: v.h / 2 / abs(u.y)))
          of vkDef: 1 / (abs(u.x) / (v.w / 2) + abs(u.y) / (v.h / 2))
          of vkOne: v.h / 2
  (v.x + u.x * s, v.y + u.y * s)

func bez*(p: openArray[Pt]; t: float): Pt =
  let u = 1 - t
  let w = [u * u * u, 3 * u * u * t, 3 * u * t * t, t * t * t]
  for i in 0 .. 3:
    result.x += w[i] * p[i].x
    result.y += w[i] * p[i].y

type Pen = object
  d: Drawing
  taken: seq[Box]                          ## variables, loops and labels already there
  wait: seq[(string, seq[Pt], int)]        ## labels and their edges, set once every line is drawn
  edge: int                                ## the one being drawn
  centre: Pt                               ## the middle of the picture
  measure: Measure

proc grow(p: var Pen; q: Pt) =
  (p.d.x0, p.d.y0) = (min(p.d.x0, q.x), min(p.d.y0, q.y))
  (p.d.x1, p.d.y1) = (max(p.d.x1, q.x), max(p.d.y1, q.y))

proc add(p: var Pen; s: Shape) =
  p.d.shapes.add s
  case s.kind
  of skEllipse:
    p.grow((s.pts[0].x - s.pts[1].x, s.pts[0].y - s.pts[1].y))
    p.grow((s.pts[0].x + s.pts[1].x, s.pts[0].y + s.pts[1].y))
  of skCurve:
    for i in 0 .. 8: p.grow(bez(s.pts, float(i) / 8))
  of skPoly:
    for q in s.pts: p.grow(q)
  of skText: discard

proc head(p: var Pen; tip, dir: Pt; colour: string) =
  let u = unit(dir.x, dir.y)
  let b: Pt = (tip.x - u.x * HeadLen, tip.y - u.y * HeadLen)
  p.add Shape(kind: skPoly, fill: colour, pts: @[tip, (b.x - u.y * HeadHalf, b.y + u.x * HeadHalf),
                                                 (b.x + u.y * HeadHalf, b.y - u.x * HeadHalf)])

proc label(p: var Pen; text: string; spots: openArray[Pt]) =
  if text.len > 0: p.wait.add (text, @spots, p.edge)

proc setLabel(p: var Pen; text: string; spots: seq[Pt]; edge: int) =
  ## On a white patch, at the first spot that covers no variable or other label,
  ## or else the one that covers least.
  let (w, h) = (p.measure(text, LabelPx) + 6, LabelPx * 1.3)
  proc box(q: Pt): Box = (q.x - w / 2, q.y - h / 2, q.x + w / 2, q.y + h / 2)
  var at = spots[0]
  var least = Inf
  for q in spots:
    let b = box(q)
    var covered = 0.0
    for o in p.taken: covered += max(0.0, min(b.x1, o.x1) - max(b.x0, o.x0)) * max(0.0, min(b.y1, o.y1) - max(b.y0, o.y0))
    if covered < least - 1e-6: (least, at) = (covered, q)
  let b = box(at)
  p.taken.add b
  p.d.edges[edge].tag = b
  p.add Shape(kind: skPoly, fill: "#ffffff", pts: @[(b.x0, b.y0), (b.x1, b.y0), (b.x1, b.y1), (b.x0, b.y1)])
  p.add Shape(kind: skText, pts: @[at], text: text, size: LabelPx, fill: Ink)

proc curve(p: var Pen; pts: seq[Pt]; colour: string; heads: int) =
  ## The line stops inside its arrowheads, so their tips stay sharp.
  p.d.edges[p.edge].pts = pts
  var q = pts
  let (u1, u0) = (unit(pts[3].x - pts[2].x, pts[3].y - pts[2].y), unit(pts[0].x - pts[1].x, pts[0].y - pts[1].y))
  q[3] = (pts[3].x - u1.x * HeadLen * 0.7, pts[3].y - u1.y * HeadLen * 0.7)
  if heads == 2: q[0] = (pts[0].x - u0.x * HeadLen * 0.7, pts[0].y - u0.y * HeadLen * 0.7)
  p.add Shape(kind: skCurve, pts: q, stroke: colour, width: LineW)
  p.head(pts[3], u1, colour)
  if heads == 2: p.head(pts[0], u0, colour)

proc straight(p: var Pen; e: Edge; colour: string) =
  let (s, t) = (border(e.a, e.b.x - e.a.x, e.b.y - e.a.y), border(e.b, e.a.x - e.b.x, e.a.y - e.b.y))
  proc at(f: float): Pt = (s.x + (t.x - s.x) * f, s.y + (t.y - s.y) * f)
  p.curve(@[s, at(1 / 3), at(2 / 3), t], colour, 1)
  if e.data:
    let (m, r) = (at(0.55), 7.0)
    p.add Shape(kind: skPoly, fill: "#ffffff", stroke: colour, width: LineW,
                pts: @[(m.x, m.y - r), (m.x + r, m.y), (m.x, m.y + r), (m.x - r, m.y)])
    p.taken.add (m.x - r, m.y - r, m.x + r, m.y + r)
    let w = p.measure(e.text, LabelPx) / 2 + r + 6
    p.label(e.text, [(m.x + w, m.y), (m.x - w, m.y), (m.x, m.y + r + 11)])
  else:
    var spots = @[at(0.5)]
    for i in 1 .. 9: spots.add [at(0.5 - 0.035 * float(i)), at(0.5 + 0.035 * float(i))]
    p.label(e.text, spots)

func apex(a, b: Var; centre: Pt): Pt =
  ## What a covariance arc bends towards: away from the middle of the picture.
  let m: Pt = ((a.x + b.x) / 2, (a.y + b.y) / 2)
  var n = unit(-(b.y - a.y), b.x - a.x)
  if (m.x - centre.x) * n.x + (m.y - centre.y) * n.y < 0: n = (-n.x, -n.y)
  let bulge = clamp(0.3 * hypot(b.x - a.x, b.y - a.y), 36.0, 170.0)
  (m.x + n.x * bulge, m.y + n.y * bulge)

proc bow(p: var Pen; e: Edge; colour: string) =
  let (a, b) = (e.a, e.b)
  let c = apex(a, b, p.centre)
  let (s, t) = (border(a, c.x - a.x, c.y - a.y), border(b, c.x - b.x, c.y - b.y))
  proc towards(q: Pt): Pt = (q.x + (c.x - q.x) * 0.66, q.y + (c.y - q.y) * 0.66)
  let pts = @[s, towards(s), towards(t), t]
  p.curve(pts, colour, 2)
  p.label(e.text, [bez(pts, 0.5), bez(pts, 0.38), bez(pts, 0.62), bez(pts, 0.27), bez(pts, 0.73), bez(pts, 0.2), bez(pts, 0.8)])

proc loop(p: var Pen; e: Edge; colour: string) =
  ## A variance, on the side the variable's other arrows leave most free.
  let v = e.a
  var side: Pt = (0.0, -1.0)
  var best = Inf
  for s in [(0.0, -1.0), (0.0, 1.0), (-1.0, 0.0), (1.0, 0.0)]:
    var score = -1.0
    for o in p.d.edges:
      if o.kind != ekLoop and (o.a == v or o.b == v):
        let m = if o.a == v: o.b else: o.a
        let aim: Pt = if o.kind == ekCov: apex(o.a, o.b, p.centre) else: (m.x, m.y)
        let u = unit(aim.x - v.x, aim.y - v.y)
        score = max(score, u.x * s[0] + u.y * s[1])
    if s[0] != 0: score += 0.25                   # above or below, unless crowded
    if score < best - 1e-6: (best, side) = (score, (s[0], s[1]))
  let n: Pt = (-side.y, side.x)
  let half = 9.0
  let tip: Pt = (v.x + side.x * v.w / 2, v.y + side.y * v.h / 2)
  var (s, t) = ((x: tip.x - n.x * half, y: tip.y - n.y * half), (x: tip.x + n.x * half, y: tip.y + n.y * half))
  if v.kind != vkObserved:                        # ends on the curve, not on its tangent
    s = border(v, s.x - v.x, s.y - v.y)
    t = border(v, t.x - v.x, t.y - v.y)
  let (out1, wide) = (34.0, 13.0)
  let pts: seq[Pt] = @[s, (s.x + side.x * out1 - n.x * wide, s.y + side.y * out1 - n.y * wide),
                       (t.x + side.x * out1 + n.x * wide, t.y + side.y * out1 + n.y * wide), t]
  p.curve(pts, colour, 2)
  let top = bez(pts, 0.5)
  p.taken.add (min(top.x, v.x - 10 * abs(side.y)), min(top.y, v.y - 10 * abs(side.x)), max(top.x, v.x + 10 * abs(side.y)),
               max(top.y, v.y + 10 * abs(side.x)))
  let off = if side.x != 0: p.measure(e.text, LabelPx) / 2 + 5 else: 11.0
  p.label(e.text, [(top.x + side.x * off, top.y + side.y * off)])

proc variable(p: var Pen; v: Var) =
  let c = coloursOf(v)
  let line = if v.kind == vkOne: c.line else: "#000000"
  let (w, h) = (v.w / 2, v.h / 2)
  var pts: seq[Pt]
  case v.kind
  of vkLatent: pts = @[(v.x, v.y), (w, h)]
  of vkObserved: pts = @[(v.x - w, v.y - h), (v.x + w, v.y - h), (v.x + w, v.y + h), (v.x - w, v.y + h)]
  of vkDef: pts = @[(v.x, v.y - h), (v.x + w, v.y), (v.x, v.y + h), (v.x - w, v.y)]
  of vkOne: pts = @[(v.x, v.y - h), (v.x + w, v.y + h), (v.x - w, v.y + h)]
  p.add Shape(kind: (if v.kind == vkLatent: skEllipse else: skPoly), pts: pts, fill: c.fill, stroke: line, width: LineW)
  p.add Shape(kind: skText, pts: @[(v.x, v.y + (if v.kind == vkOne: 6.0 else: 0.0))], text: v.caption, size: NodePx,
              fill: c.text)

proc draw*(l: PathList; o: Options; measure: Measure): Drawing =
  var p = Pen(d: build(l, o, measure), measure: measure)
  p.d.arrange()
  (p.d.x0, p.d.y0, p.d.x1, p.d.y1) = (Inf, Inf, -Inf, -Inf)
  for v in p.d.vars: p.taken.add (v.x - v.w / 2, v.y - v.h / 2, v.x + v.w / 2, v.y + v.h / 2)
  p.centre = (mean(p.d.vars.mapIt(it.x)), mean(p.d.vars.mapIt(it.y)))
  let edges = p.d.edges
  for i, e in edges:
    p.edge = i
    let colour = coloursOf(e.a).line
    case e.kind
    of ekPath: p.straight(e, colour)
    of ekCov: p.bow(e, colour)
    of ekLoop: p.loop(e, colour)
  for v in p.d.vars: p.variable(v)
  proc room(w: (string, seq[Pt], int)): float =
    hypot(w[1][^1].x - w[1][^min(2, w[1].len)].x, w[1][^1].y - w[1][^min(2, w[1].len)].y) - p.measure(w[0], LabelPx)
  let wait = p.wait.sorted(proc(a, b: (string, seq[Pt], int)): int = cmp(room(a), room(b)))  # least choice first
  for (text, spots, edge) in wait: p.setLabel(text, spots, edge)
  p.d

proc places*(d: Drawing): OrderedTable[string, (float, float)] =
  for v in d.vars: result[v.id] = (v.x, v.y)
