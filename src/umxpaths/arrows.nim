## What each umxPath() / mxPath() call draws: its arrows, one by one. The rules
## are umx's and OpenMx's own (shortcuts such as v1m0 and fromEach, connect=,
## recycling of values and labels); tests/compare_umx.R checks them against the
## real functions.
import std/[strutils, math, tables, sequtils]
import rparse, values

type
  Arrow* = object
    frm*, to*: string        ## "one" is the constant (means)
    heads*: int              ## 1 or 2
    free*: bool
    value*: float            ## NaN: not set
    label*: string           ## "": none; "data.x": a definition variable
    lbound*, ubound*: float  ## NaN: none
    call*: int               ## which path call drew it
  PathCall = object
    frm, to, arrows, free, values, labels, lbound, ubound: Value
    connect: string

const
  UmxArgs = ["from", "to", "with", "var", "cov", "means", "v1m0", "v.m.", "v0m0", "v.m0", "v0m.", "fixedAt",
             "freeAt", "firstAt", "unique.bivariate", "unique.pairs", "fromEach", "forms", "Cholesky", "defn",
             "connect", "arrows", "free", "values", "labels", "lbound", "ubound", "hasMeans"]
  MxArgs = ["from", "to", "connect", "arrows", "free", "values", "labels", "lbound", "ubound"]
  MxExact = ["joinKey", "step"]

proc bad(n: Node; msg: string) {.noreturn.} =
  let e = newException(NotLiteral, msg)
  e.at = n.a
  raise e

proc isPathCall*(n: Node): bool = n != nil and n.kind == nCall and n.text in ["umxPath", "mxPath"]

proc matchArgs(n: Node; env: Env): Table[string, Value] =
  ## R's argument matching: exact names, then unique partial ones (Onyx writes
  ## `value=` and `label=`), then by position.
  let formals = if n.text == "umxPath": @UmxArgs else: @MxArgs
  var nodes: Table[string, Node]
  var rest: seq[(string, Node)]
  for a in n.args:
    if a.value.isNil: continue
    if a.name.len > 0 and (a.name in formals or a.name in MxExact): nodes[a.name] = a.value
    else: rest.add (a.name, a.value)
  var unnamed: seq[Node]
  for (name, v) in rest:
    if name.len == 0: unnamed.add v
    else:
      let hits = formals.filterIt(it.startsWith(name) and it notin nodes)
      if hits.len != 1: bad(n, "unknown argument '" & name & "'")
      nodes[hits[0]] = v
  var i = 0
  for v in unnamed:
    while i < formals.len and formals[i] in nodes: inc i
    if i >= formals.len: bad(n, "too many arguments")
    nodes[formals[i]] = v
  for k, v in nodes: result[k] = eval(v, env)

proc isNA(v: Value): bool = v.allIt(it.kind == ekNA)
proc rep(e: Elem; n: int): Value = newSeqWith(n, e)

proc expand(n: Node; p: PathCall; idx: int): seq[Arrow] =
  var frm = p.frm
  var to = if p.to.isNA: p.frm else: p.to
  if p.connect != "single":
    let (f0, t0) = (frm, to)
    frm = @[]
    to = @[]
    var seen: seq[(string, string)]
    for f in f0:
      for t in t0:
        let pair = if f.str <= t.str: (f.str, t.str) else: (t.str, f.str)
        let dup = p.connect.startsWith("unique") and pair in seen
        seen.add pair
        if not dup and not (p.connect.endsWith("bivariate") and f.str == t.str):
          frm.add f
          to.add t
  let m = max(frm.len, to.len)
  if frm.len == 0 or to.len == 0: return
  proc at(v: Value; i: int): Elem = (if v.len == 0: NA else: v[i mod v.len])
  proc number(e: Elem): float = (if e.kind == ekNum: e.num elif e.kind == ekBool: float(ord(e.flag)) else: NaN)
  for v in [p.arrows, p.free, p.values, p.labels, p.lbound, p.ubound]:
    if v.len > m: bad(n, "more values than paths (" & $v.len & " for " & $m & ")")
  for i in 0 ..< m:
    let (f, t) = (frm.at(i), to.at(i))
    if f.kind != ekStr or t.kind != ekStr: bad(n, "'from' and 'to' must be names")
    let heads = int(number(p.arrows.at(i)))
    if heads in 1 .. 2:
      let l = p.labels.at(i)
      result.add Arrow(frm: f.str, to: t.str, heads: heads, free: p.free.at(i).flag,
                       value: number(p.values.at(i)), label: (if l.kind == ekNA: "" else: toStr(l)),
                       lbound: number(p.lbound.at(i)), ubound: number(p.ubound.at(i)), call: idx)

proc umxCalls(n: Node; a: Table[string, Value]): seq[PathCall] =
  ## umxPath()'s shortcuts as the mxPath() calls it makes.
  proc get(k: string; default: Value = @[]): Value = a.getOrDefault(k, default)
  let na = @[NA]
  let (yes, no) = (@[flag(true)], @[flag(false)])
  var (free, vals, labels) = (get("free", yes), get("values", na), get("labels", na))
  var (lb, ub) = (get("lbound", na), get("ubound", na))
  proc mx(frm, to, arrows, free, values, labels, lb, ub: Value; connect = "single"): PathCall =
    PathCall(frm: frm, to: to, arrows: arrows, free: free, values: values, labels: labels, lbound: lb, ubound: ub,
             connect: connect)
  let (one, h1, h2) = (@[str("one")], @[num(1)], @[num(2)])
  let (v0, v1) = (@[num(0)], @[num(1)])
  let shortcuts = ["with", "cov", "var", "forms", "means", "fromEach", "unique.bivariate", "unique.pairs", "v.m.",
                   "v1m0", "v0m0", "v.m0", "v0m.", "defn", "Cholesky"]
  var used: seq[string]
  for s in shortcuts:
    if get(s).len > 0: used.add s
  if used.len > 1: bad(n, "umxPath() takes one of " & used.join(" / ") & " at a time")
  let kind = if used.len == 1: used[0] else: ""
  let nodes = if kind.len > 0: get(kind) else: @[]

  case kind
  of "defn":
    var names, labs: Value
    if labels.anyIt(it.kind == ekNA):
      for d in nodes:
        names.add str("def_" & d.str)
        labs.add str("data." & d.str)
    else:
      if labels.len != nodes.len: bad(n, "defn needs one label per definition variable")
      names = nodes
      let prefixed = labels.anyIt("data." in it.str)
      for l in labels: labs.add (if prefixed: l else: str("data." & l.str))
    return @[mx(names, names, h2, no, v0, na, v0, na), mx(one, names, h1, no, na, labs, na, na)]
  of "v1m0", "v.m.", "v0m0", "v.m0", "v0m.":
    var (lv, lm) = (na, na)
    if labels.anyIt(it.kind != ekNA):
      if labels.len != 2: bad(n, "with " & kind & ", give two labels (variance, mean) or none")
      (lv, lm) = (@[labels[0]], @[labels[1]])
    case kind
    of "v1m0": return @[mx(nodes, na, h2, no, v1, lv, v0, ub), mx(one, nodes, h1, no, v0, lm, lb, ub)]
    of "v.m.": return @[mx(nodes, na, h2, yes, v1, lv, v0, ub), mx(one, nodes, h1, yes, v0, lm, lb, ub)]
    of "v0m0": return @[mx(nodes, na, h2, no, v0, lv, na, na), mx(one, nodes, h1, no, v0, lm, na, na)]
    of "v.m0":
      return @[mx(nodes, na, h2, yes, vals.mapIt(if it.kind == ekNA: num(1) else: it), lv, na, na),
               mx(one, nodes, h1, no, v0, lm, na, na)]
    else:
      var (vv, vm) = (v0, v0)
      if not vals.isNA:
        if vals.len == 2: (vv, vm) = (@[vals[0]], @[vals[1]])
        elif vals.len == 1: vm = vals
        else: bad(n, "v0m. takes one or two values")
      return @[mx(nodes, na, h2, no, vv, lv, na, na), mx(one, nodes, h1, yes, vm, lm, na, na)]
  of "Cholesky":
    let to = get("to")
    if to.len < nodes.len: bad(n, "Cholesky needs at least as many 'to' variables as latents")
    var frm2, to2, labs, lbs: Value
    for i, f in nodes:
      for j in i ..< to.len:
        frm2.add f
        to2.add to[j]
        labs.add str(f.str & "_to_" & to[j].str)
    if lb.isNA:                               # umx's own order: by 'to', not by 'from'
      for j in 0 ..< to.len:
        for i in 0 .. min(j, nodes.high): lbs.add (if i == j: num(1e-6) else: NA)
    else: lbs = lb
    return @[mx(frm2, to2, h1, free, vals, (if labels.isNA: labs else: labels), lbs, ub)]
  of "forms":
    let frm = get("from")
    if frm.len == 0: bad(n, "forms needs 'from'")
    result = @[mx(frm, na, h2, yes, na, na, na, na, "unique.bivariate"), mx(frm, nodes, h1, no, v1, na, na, na),
               mx(nodes, na, h2, no, v0, na, na, na)]
    let means = get("hasMeans").len == 0 or get("hasMeans")[0].flag
    if means: result.add mx(one, nodes, h1, no, v0, na, na, na)
    result.add mx(frm, na, h2, yes, v1, labels, v0, ub)
    if means: result.add mx(one, frm, h1, yes, v0, labels, lb, ub)
    return
  else: discard

  var (frm, to, arrows) = (get("from"), get("to", na), get("arrows", h1))
  var connect = if get("connect").len == 1: toStr(get("connect")[0]) else: "single"
  case kind
  of "with":
    if frm.len == 0: bad(n, "with needs 'from'")
    (to, arrows, connect) = (nodes, h2, "single")
  of "cov":
    if nodes.len != 2: bad(n, "cov takes two variables")
    (frm, to, arrows, connect) = (@[nodes[0]], @[nodes[1]], h2, "single")
  of "var":
    (frm, to, arrows, connect) = (nodes, nodes, h2, "single")
    if lb.isNA: lb = v0
  of "means": (frm, to, arrows, connect) = (one, nodes, h1, "single")
  of "unique.bivariate", "unique.pairs": (frm, arrows, connect) = (nodes, h2, kind)
  of "fromEach": (frm, arrows, connect) = (nodes, h1, "all.bivariate")
  else:
    if frm.len == 0: bad(n, "umxPath() needs at least 'from'")
  let pins = ["fixedAt", "freeAt", "firstAt"].filterIt(get(it).len > 0)
  if pins.len > 1: bad(n, "set one of fixedAt, freeAt and firstAt")
  if pins == @["firstAt"]:
    let m = max(frm.len, to.len)
    free = rep(flag(true), m)
    free[0] = flag(false)
    vals = rep(NA, m)
    vals[0] = get("firstAt")[0]
  elif pins == @["fixedAt"]: (free, vals) = (no, get("fixedAt"))
  elif pins == @["freeAt"]: (free, vals) = (yes, get("freeAt"))
  @[mx(frm, to, arrows, free, vals, labels, lb, ub, connect)]

proc arrowsOf*(n: Node; env: Env; idx: int): seq[Arrow] =
  ## The arrows of one path call, in OpenMx's order.
  let a = matchArgs(n, env)
  if n.text == "umxPath":
    for p in umxCalls(n, a): result.add expand(n, p, idx)
  else:
    let na = @[NA]
    proc get(k: string; default: Value): Value = a.getOrDefault(k, default)
    if "from" notin a: bad(n, "mxPath() needs 'from'")
    result = expand(n, PathCall(frm: a["from"], to: get("to", na), arrows: get("arrows", @[num(1)]),
                                free: get("free", @[flag(true)]), values: get("values", na),
                                labels: get("labels", na), lbound: get("lbound", na), ubound: get("ubound", na),
                                connect: (if "connect" in a: toStr(a["connect"][0]) else: "single")), idx)

proc settled*(arrows: seq[Arrow]): seq[Arrow] =
  ## The model the arrows add up to: a later path replaces an earlier one
  ## between the same two variables, as in OpenMx.
  var at: Table[(string, string, int), int]
  for a in arrows:
    let key = if a.heads == 2 and a.to < a.frm: (a.to, a.frm, 2) else: (a.frm, a.to, a.heads)
    if key in at: result[at[key]] = a
    else:
      at[key] = result.len
      result.add a
