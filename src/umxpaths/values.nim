## The values a path call's arguments can take: vectors of text, numbers or
## TRUE/FALSE, with NA, worked out from the code alone (no R running). Plain
## literals, c(), a:b, arithmetic, rep(), paste0() and variables assigned
## earlier in the file are understood; anything else raises NotLiteral with the
## place, so the caller can point at it.
import std/[strutils, math, tables]
import rparse

type
  ElemKind* = enum ekNA, ekNum, ekStr, ekBool
  Elem* = object
    kind*: ElemKind
    num*: float
    str*: string
    flag*: bool
  Value* = seq[Elem]         ## NULL is the empty vector
  Env* = Table[string, Value]
  NotLiteral* = object of ValueError
    at*: int

const NA* = Elem(kind: ekNA)

proc num*(x: float): Elem = Elem(kind: ekNum, num: x)
proc str*(x: string): Elem = Elem(kind: ekStr, str: x)
proc flag*(x: bool): Elem = Elem(kind: ekBool, flag: x)

proc fmtNum*(x: float): string =
  ## A number as R would take it back: 1, 0.36, 1e-06.
  if x == Inf: return "Inf"
  if x == -Inf: return "-Inf"
  if x == round(x) and abs(x) < 1e15: return $int64(x)
  if abs(x) >= 1e-4:
    result = $x
  else:
    result = formatFloat(x, ffScientific, 15)
    let e = result.find('e')
    var m = result[0 ..< e]
    if '.' in m: m = m.strip(leading = false, chars = {'0'}).strip(leading = false, chars = {'.'})
    result = m & result[e .. ^1]

proc toStr*(e: Elem): string =
  case e.kind
  of ekNA: "NA"
  of ekNum: fmtNum(e.num)
  of ekStr: e.str
  of ekBool: (if e.flag: "TRUE" else: "FALSE")

proc toNum(e: Elem): float =
  case e.kind
  of ekNum: e.num
  of ekBool: float(ord(e.flag))
  else: NaN

proc cannot(n: Node; what: string) {.noreturn.} =
  let e = newException(NotLiteral, what)
  e.at = n.a
  raise e

proc combine(parts: seq[Value]): Value =
  ## c(): everything becomes text if any part is text, else numbers if any is.
  for p in parts: result.add p
  var hasStr, hasNum = false
  for e in result:
    if e.kind == ekStr: hasStr = true
    elif e.kind == ekNum: hasNum = true
  for e in result.mitems:
    if e.kind != ekNA:
      if hasStr: e = str(toStr(e))
      elif hasNum: e = num(toNum(e))

proc eval*(n: Node; env: Env): Value

proc evalArgs(n: Node; env: Env): seq[(string, Value)] =
  for a in n.args:
    if a.value.isNil: cannot(n, "an empty argument")
    result.add (a.name, eval(a.value, env))

proc evalCall(n: Node; env: Env): Value =
  let fn = n.text
  case fn
  of "c", "unlist", "as.character", "as.numeric", "paste0", "paste", "rep", "seq", "seq_len", "seq_along",
     "rev", "length", "sqrt", "exp", "log", "abs", "round": discard
  else: cannot(n, if fn.len > 0: "'" & fn & "()' needs R to run" else: "a computed call")
  let args = evalArgs(n, env)
  var plain: seq[Value]
  var named: Table[string, Value]
  for (k, v) in args:
    if k.len > 0 and fn notin ["c", "unlist"]: named[k] = v
    else: plain.add v
  proc first(i: int; key: string): Value =
    if key in named: named[key] elif i < plain.len: plain[i] else: @[]
  case fn
  of "c", "unlist": result = combine(plain)
  of "as.character":
    for e in first(0, "x"): result.add (if e.kind == ekNA: e else: str(toStr(e)))
  of "as.numeric":
    for e in first(0, "x"): result.add (if e.kind == ekNA: e else: num(toNum(e)))
  of "paste0", "paste":
    let sep = if fn == "paste0": "" elif "sep" in named: toStr(named["sep"][0]) else: " "
    if "collapse" in named: cannot(n, "paste() with collapse")
    var m = 0
    for p in plain: m = max(m, p.len)
    for i in 0 ..< m:
      var s: seq[string]
      for p in plain:
        if p.len > 0: s.add toStr(p[i mod p.len])
      result.add str(s.join(sep))
  of "rep":
    let x = first(0, "x")
    let each = if "each" in named: int(toNum(named["each"][0])) else: 1
    for e in x:
      for _ in 1 .. each: result.add e
    let t = first(1, "times")
    if t.len == 1:
      let one = result
      result = @[]
      for _ in 1 .. int(toNum(t[0])): result.add one
    elif t.len > 1: cannot(n, "rep() with several times")
  of "seq":
    let (a, b, by) = (first(0, "from"), first(1, "to"), first(2, "by"))
    if a.len != 1 or b.len != 1: cannot(n, "this form of seq()")
    let step = if by.len == 1: toNum(by[0]) elif toNum(b[0]) >= toNum(a[0]): 1.0 else: -1.0
    if step == 0: cannot(n, "seq() with by = 0")
    var x = toNum(a[0])
    while (if step > 0: x <= toNum(b[0]) + 1e-10 else: x >= toNum(b[0]) - 1e-10):
      result.add num(x)
      x += step
  of "seq_len":
    for i in 1 .. int(toNum(first(0, "length.out")[0])): result.add num(float(i))
  of "seq_along":
    for i in 1 .. first(0, "along.with").len: result.add num(float(i))
  of "length": result = @[num(float(first(0, "x").len))]
  of "rev":
    let x = first(0, "x")
    for i in countdown(x.high, 0): result.add x[i]
  else:
    for e in first(0, "x"):
      let x = toNum(e)
      result.add num(case fn
                     of "sqrt": sqrt(x)
                     of "exp": exp(x)
                     of "log": ln(x)
                     of "abs": abs(x)
                     else: round(x))

proc arith(n: Node; a, b: Value): Value =
  if a.len == 0 or b.len == 0: return
  for i in 0 ..< max(a.len, b.len):
    let (p, q) = (a[i mod a.len], b[i mod b.len])
    if p.kind == ekNA or q.kind == ekNA: result.add NA
    else:
      let (x, y) = (toNum(p), toNum(q))
      result.add num(case n.text
                     of "+": x + y
                     of "-": x - y
                     of "*": x * y
                     of "/": x / y
                     else: pow(x, y))

proc index(n: Node; x, i: Value): Value =
  if i.len > 0 and i[0].kind == ekBool:
    for k in 0 ..< x.len:
      if i[k mod i.len].flag: result.add x[k]
  elif i.len > 0 and toNum(i[0]) < 0:
    for k in 0 ..< x.len:
      var drop = false
      for e in i: drop = drop or int(-toNum(e)) == k + 1
      if not drop: result.add x[k]
  else:
    for e in i:
      let k = int(toNum(e))
      if e.kind != ekNum or k < 0 or k > x.len: cannot(n, "an index outside its vector")
      if k > 0: result.add x[k - 1]               # x[0] is nothing in R

proc eval*(n: Node; env: Env): Value =
  case n.kind
  of nNum: result = @[num(n.num)]
  of nStr: result = @[str(n.text)]
  of nIdent:
    case n.text
    of "TRUE", "T": result = @[flag(true)]
    of "FALSE", "F": result = @[flag(false)]
    of "NA", "NA_character_", "NA_real_": result = @[NA]
    of "NULL": result = @[]
    of "Inf": result = @[num(Inf)]
    of "pi": result = @[num(PI)]
    else:
      if n.text notin env: cannot(n, "the variable '" & n.text & "' is not a plain list of names or numbers here")
      result = env[n.text]
  of nUnary:
    let x = eval(n.kids[0], env)
    case n.text
    of "(", "+": result = x
    of "-":
      for e in x: result.add (if e.kind == ekNA: e else: num(-toNum(e)))
    of "!":
      for e in x: result.add (if e.kind == ekNA: e else: flag(toNum(e) == 0))
    else: cannot(n, "a formula")
  of nBinary:
    let (a, b) = (eval(n.kids[0], env), eval(n.kids[1], env))
    case n.text
    of "+", "-", "*", "/", "^": result = arith(n, a, b)
    of ":":
      if a.len != 1 or b.len != 1: cannot(n, "a range with several ends")
      var (x, y) = (toNum(a[0]), toNum(b[0]))
      if abs(y - x) > 1e5: cannot(n, "a very long range")
      let step = if y >= x: 1.0 else: -1.0
      while (if step > 0: x <= y + 1e-10 else: x >= y - 1e-10):
        result.add num(x)
        x += step
    else: cannot(n, "'" & n.text & "' needs R to run")
  of nIndex:
    if n.args.len != 1 or n.args[0].value.isNil: cannot(n, "a matrix index")
    result = index(n, eval(n.kids[0], env), eval(n.args[0].value, env))
  of nCall: result = evalCall(n, env)
  of nBlock, nLoop, nOther: cannot(n, "this expression needs R to run")
