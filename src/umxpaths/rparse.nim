## A small parser for R source: enough of the grammar to find path lists and
## read their arguments. It keeps the place (byte span) of every expression, so
## a diagram can be tied back to the code it came from. Code it cannot parse is
## skipped up to the next line and reported, never guessed at.
import std/[strutils, parseutils]

type
  TokKind* = enum tkNum, tkStr, tkIdent, tkOp, tkNewline, tkEnd
  Tok* = object
    kind*: TokKind
    text*: string            ## the operator, name, string value or number
    num*: float
    a*, b*: int              ## byte span, b exclusive
  Comment* = object
    text*: string
    a*, b*: int

  NodeKind* = enum nNum, nStr, nIdent, nCall, nIndex, nUnary, nBinary, nBlock, nLoop, nOther
  Arg* = object
    name*: string
    value*: Node             ## nil for an empty argument
  Node* = ref object
    kind*: NodeKind
    text*: string            ## name, string, operator, or the called function
    num*: float
    kids*: seq[Node]
    args*: seq[Arg]
    a*, b*: int

  RParseError* = object of ValueError
    at*: int
  Issue* = tuple[at: int; msg: string]

const
  TwoPlus = ["<<-", "->>", "|>", "<-", "->", "<=", ">=", "==", "!=", "&&", "||", ":::", "::", ":=", "\\("]

proc fail(at: int; msg: string) {.noreturn.} =
  let e = newException(RParseError, msg)
  e.at = at
  raise e

proc lineOf*(src: string; at: int): int =
  ## 1-based line of a byte offset.
  result = 1
  for i in 0 ..< min(at, src.len):
    if src[i] == '\n': inc result

# -- tokens ------------------------------------------------------------------

proc readString(src: string; i: var int): string =
  let q = src[i]
  let start = i
  inc i
  while i < src.len and src[i] != q:
    if src[i] == '\\' and i + 1 < src.len:
      inc i
      case src[i]
      of 'n': result.add '\n'
      of 't': result.add '\t'
      else: result.add src[i]
    else: result.add src[i]
    inc i
  if i >= src.len: fail(start, "a string is not closed")
  inc i

proc tokenize*(src: string; comments: var seq[Comment]; issues: var seq[Issue]): seq[Tok] =
  var i = 0
  while i < src.len:
    let c = src[i]
    let a = i
    if c == '\n':
      inc i
      result.add Tok(kind: tkNewline, text: "\n", a: a, b: i)
    elif c in {' ', '\t', '\r', '\f'}: inc i
    elif c == '#':
      while i < src.len and src[i] != '\n': inc i
      comments.add Comment(text: src[a ..< i], a: a, b: i)
    elif c in {'"', '\''}:
      try:
        let s = readString(src, i)
        result.add Tok(kind: tkStr, text: s, a: a, b: i)
      except RParseError as e:
        issues.add (e.at, e.msg)
        i = src.len
    elif c == '`':
      inc i
      while i < src.len and src[i] != '`': inc i
      inc i
      result.add Tok(kind: tkIdent, text: src[a + 1 ..< min(i, src.len) - 1], a: a, b: min(i, src.len))
    elif c.isDigit or (c == '.' and i + 1 < src.len and src[i + 1].isDigit):
      var x: float
      if c == '0' and i + 1 < src.len and src[i + 1] in {'x', 'X'}:
        var h: BiggestInt
        i += parseHex(src, h, i)
        x = float(h)
      else: i += parseFloat(src, x, i)
      if i == a: inc i                              # never stall
      if i < src.len and src[i] == 'L': inc i
      result.add Tok(kind: tkNum, num: x, text: src[a ..< i], a: a, b: i)
    elif c.isAlphaAscii or c in {'.', '_'} or ord(c) >= 128:
      while i < src.len and (src[i].isAlphaNumeric or src[i] in {'.', '_'} or ord(src[i]) >= 128): inc i
      result.add Tok(kind: tkIdent, text: src[a ..< i], a: a, b: i)
    elif c == '%':
      inc i
      while i < src.len and src[i] notin {'%', '\n'}: inc i
      if i < src.len: inc i
      result.add Tok(kind: tkOp, text: "%%", a: a, b: i)
    else:
      var op = $c
      for t in TwoPlus:
        if src.continuesWith(t, i): op = t; break
      if op == "\\(": op = "\\"                     # \(x) x: a function
      i += op.len
      result.add Tok(kind: tkOp, text: op, a: a, b: i)
  result.add Tok(kind: tkEnd, a: src.len, b: src.len)

# -- expressions -------------------------------------------------------------

type Parser = object
  toks: seq[Tok]
  p: int
  inParens: int              ## > 0: newlines are spaces

proc skipNl(s: var Parser) =
  while s.toks[s.p].kind == tkNewline: inc s.p

proc cur(s: var Parser): Tok =
  if s.inParens > 0: s.skipNl()
  s.toks[s.p]

proc isOp(t: Tok; op: string): bool = t.kind == tkOp and t.text == op

proc expect(s: var Parser; op: string) =
  let t = s.cur
  if not t.isOp(op): fail(t.a, "expected '" & op & "'")
  inc s.p

proc binding(op: string): tuple[l, r: int] =
  ## Precedence (left, right); R's table, low to high.
  case op
  of "?": (1, 2)
  of "=": (4, 3)
  of "<-", "<<-", ":=": (6, 5)
  of "->", "->>": (7, 8)
  of "~": (9, 10)
  of "||", "|": (11, 12)
  of "&&", "&": (13, 14)
  of "==", "!=", "<", ">", "<=", ">=": (17, 18)
  of "+", "-": (19, 20)
  of "*", "/": (21, 22)
  of "%%", "|>": (23, 24)
  of ":": (25, 26)
  of "^": (30, 29)
  else: (0, 0)

proc expr(s: var Parser; minBp = 0): Node

proc arguments(s: var Parser; close: string): seq[Arg] =
  inc s.inParens
  while not s.cur.isOp(close):
    if s.cur.isOp(","):
      result.add Arg()
      inc s.p
    else:
      var arg = Arg()
      let t = s.cur
      let save = s.p
      if t.kind in {tkIdent, tkStr}:
        inc s.p
        if s.cur.isOp("="):
          inc s.p
          arg.name = t.text
        else: s.p = save
      if not (s.cur.isOp(",") or s.cur.isOp(close)): arg.value = s.expr(5)
      result.add arg
      if s.cur.isOp(","): inc s.p
      elif not s.cur.isOp(close): fail(s.cur.a, "expected ',' or '" & close & "'")
  dec s.inParens
  inc s.p

proc body(s: var Parser): Node =
  s.skipNl()
  s.expr(0)

proc primary(s: var Parser): Node =
  let t = s.cur
  case t.kind
  of tkNum:
    inc s.p
    result = Node(kind: nNum, num: t.num, text: t.text, a: t.a, b: t.b)
  of tkStr:
    inc s.p
    result = Node(kind: nStr, text: t.text, a: t.a, b: t.b)
  of tkIdent:
    inc s.p
    let saved = s.inParens
    case t.text
    of "function":
      s.expect("(")
      discard s.arguments(")")
      let f = s.body()
      result = Node(kind: nLoop, text: "a function", kids: @[f], a: t.a, b: f.b)
    of "for", "while":
      s.expect("(")
      inc s.inParens
      var kids: seq[Node]
      if t.text == "for":
        inc s.p                                      # the variable
        inc s.p                                      # in
      kids.add s.expr(0)
      dec s.inParens
      s.skipNl()
      s.expect(")")
      kids.add s.body()
      result = Node(kind: nLoop, text: "a " & t.text & " loop", kids: kids, a: t.a, b: kids[^1].b)
    of "repeat":
      let b = s.body()
      result = Node(kind: nLoop, text: "a repeat loop", kids: @[b], a: t.a, b: b.b)
    of "if":
      s.expect("(")
      inc s.inParens
      var kids = @[s.expr(0)]
      s.skipNl()
      s.inParens = saved
      s.expect(")")
      kids.add s.body()
      let save = s.p
      s.skipNl()
      if s.toks[s.p].kind == tkIdent and s.toks[s.p].text == "else":
        inc s.p
        kids.add s.body()
      else: s.p = save
      result = Node(kind: nOther, text: "if", kids: kids, a: t.a, b: kids[^1].b)
    else: result = Node(kind: nIdent, text: t.text, a: t.a, b: t.b)
  of tkOp:
    case t.text
    of "(":
      inc s.p
      inc s.inParens
      let e = s.expr(0)
      s.skipNl()
      dec s.inParens
      let close = s.toks[s.p]
      s.expect(")")
      result = Node(kind: nUnary, text: "(", kids: @[e], a: t.a, b: close.b)
    of "{":
      inc s.p
      let saved = s.inParens
      s.inParens = 0
      var kids: seq[Node]
      while true:
        while s.toks[s.p].kind == tkNewline or s.toks[s.p].isOp(";"): inc s.p
        if s.toks[s.p].isOp("}") or s.toks[s.p].kind == tkEnd: break
        kids.add s.expr(0)
      let close = s.toks[s.p]
      s.expect("}")
      s.inParens = saved
      result = Node(kind: nBlock, kids: kids, a: t.a, b: close.b)
    of "-", "+", "!", "~", "?":
      inc s.p
      let e = s.expr(case t.text
                     of "!": 15
                     of "~": 10
                     of "?": 2
                     else: 27)
      result = Node(kind: nUnary, text: t.text, kids: @[e], a: t.a, b: e.b)
    of "\\":
      inc s.p
      s.expect("(")
      discard s.arguments(")")
      let f = s.body()
      result = Node(kind: nLoop, text: "a function", kids: @[f], a: t.a, b: f.b)
    else: fail(t.a, "unexpected '" & t.text & "'")
  of tkNewline, tkEnd: fail(t.a, "the expression ends too early")

proc postfix(s: var Parser; start: Node): Node =
  result = start
  while true:
    let t = s.cur
    if t.kind != tkOp: break
    case t.text
    of "(":
      inc s.p
      let args = s.arguments(")")
      result = Node(kind: nCall, text: (if result.kind in {nIdent, nStr}: result.text else: ""),
                    kids: @[result], args: args, a: result.a, b: s.toks[s.p - 1].b)
    of "[":
      inc s.p
      let dbl = s.toks[s.p].isOp("[")
      if dbl: inc s.p
      let args = s.arguments("]")
      if dbl: s.expect("]")
      result = Node(kind: nIndex, text: (if dbl: "[[" else: "["), kids: @[result], args: args,
                    a: result.a, b: s.toks[s.p - 1].b)
    of "$", "@", "::", ":::":
      inc s.p
      let m = s.cur
      if m.kind notin {tkIdent, tkStr}:
        if m.isOp("("): result = s.primary()
        else: fail(m.a, "expected a name")
      else:
        inc s.p
        result = if t.text.startsWith("::"): Node(kind: nIdent, text: m.text, a: result.a, b: m.b)
                 else: Node(kind: nOther, text: t.text, kids: @[result], a: result.a, b: m.b)
    else: break

proc expr(s: var Parser; minBp = 0): Node =
  result = s.postfix(s.primary())
  while true:
    let t = s.cur
    if t.kind != tkOp: break
    let (l, r) = binding(t.text)
    if l == 0 or l < minBp: break
    inc s.p
    s.skipNl()
    let rhs = s.expr(r)
    result = Node(kind: nBinary, text: t.text, kids: @[result, rhs], a: result.a, b: rhs.b)

proc parseR*(src: string; comments: var seq[Comment]; issues: var seq[Issue]): seq[Node] =
  ## The top-level expressions of `src`.
  var s = Parser(toks: tokenize(src, comments, issues))
  while s.toks[s.p].kind != tkEnd:
    if s.toks[s.p].kind == tkNewline or s.toks[s.p].isOp(";"): inc s.p
    else:
      let from0 = s.p
      try:
        s.inParens = 0
        result.add s.expr(0)
        if s.toks[s.p].kind notin {tkNewline, tkEnd} and not s.toks[s.p].isOp(";"):
          fail(s.toks[s.p].a, "unexpected '" & s.toks[s.p].text & "'")
      except RParseError as e:
        issues.add (e.at, e.msg)
        if s.p == from0: inc s.p
        while s.toks[s.p].kind notin {tkNewline, tkEnd}: inc s.p
