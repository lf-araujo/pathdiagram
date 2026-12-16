## Finds the path lists in R code: `paths <- c(umxPath(...), ...)`, a list of
## named path objects, or the paths handed straight to umxRAM() / mxModel().
## Org and R Markdown files are read through their R blocks. The drawing's own
## facts live in comments R ignores, next to the list:
##
##   #@ place a1 120,60 e1 220,60 X1 170,160
##   #@ observed X1bin X1cont
##   #@ latent X1
import std/[strutils, tables, sets, options, math, algorithm, sequtils]
import rparse, values, arrows

type
  Site* = object                           ## a path call in the text
    a*, b*: int
    inList*: bool                          ## an element of c()/list(), so it may become several
  PathList* = object
    name*: string                          ## the variable (or function) it goes to
    a*, b*: int                            ## span of the whole statement
    line*: int
    arrows*: seq[Arrow]                    ## as written, in order
    issues*: seq[Issue]                    ## what could not be read
    observed*, latent*: HashSet[string]    ## stated in the code
    places*: OrderedTable[string, (float, float)]
    saidObserved*, saidLatent*: HashSet[string]  ## those of them from `#@` comments, which win
    first*, tail*, close*: int             ## first element, end of the last, the closing paren; 0: none
  Source* = object
    text*: string
    lists*: seq[PathList]
    issues*: seq[Issue]                    ## code the parser skipped
    sites*: seq[Site]                      ## Arrow.call is an index into these
    comments*: seq[Comment]
  PathObj = object                         ## a variable that holds paths
    arrows: seq[Arrow]
    issues: seq[Issue]
    first, tail, close: int
  Finder = object
    env: Env
    objs: Table[string, PathObj]
    lists: seq[PathList]
    sites: seq[Site]
    name: string                           ## a list to find even while it is empty

const Directive = "#@"

proc rBlocksOnly(src: string): string =
  ## The text with everything outside R blocks blanked, so offsets stay true.
  result = src
  var inside = false
  var i = 0
  while i < src.len:
    var e = src.find('\n', i)
    if e < 0: e = src.len
    let low = src[i ..< e].strip.toLowerAscii
    var keep = inside
    if not inside and (low == "#+begin_src r" or low.startsWith("#+begin_src r ") or low.startsWith("```{r")):
      inside = true
    elif inside and (low.startsWith("#+end_src") or low == "```"):
      inside = false
      keep = false
    if not keep:
      for k in i ..< e: result[k] = ' '
    i = e + 1

proc hasBlocks(src: string): bool =
  let low = src.toLowerAscii
  "#+begin_src r" in low or "```{r" in low

proc hasCall(n: Node): bool =
  if n.isNil: return false
  if isPathCall(n): return true
  for k in n.kids:
    if hasCall(k): return true
  for a in n.args:
    if hasCall(a.value): return true

proc collect(f: var Finder; n: Node): Option[PathObj] =
  ## The paths `n` stands for, if it is a path call, a c()/list() of paths or
  ## a variable holding them.
  if n.isNil: return
  if isPathCall(n):
    var o: PathObj
    f.sites.add Site(a: n.a, b: n.b)
    try: o.arrows = arrowsOf(n, f.env, f.sites.high)
    except NotLiteral as e: o.issues.add (e.at, e.msg)
    return some(o)
  case n.kind
  of nIdent:
    if n.text in f.objs: return some(f.objs[n.text])
  of nUnary:
    if n.text == "(": return f.collect(n.kids[0])
  of nCall:
    if n.text in ["c", "list", "append"]:
      var o: PathObj
      o.close = n.b - 1
      if n.args.len == 0: return some(o)              # paths <- list(), filled later
      var any = false
      var unknown: seq[Issue]
      for a in n.args:
        let part = f.collect(a.value)
        if part.isSome:
          any = true
          if isPathCall(a.value): f.sites[^1].inList = true
          if o.first == 0: o.first = a.value.a
          o.tail = a.value.b
          o.arrows.add part.get.arrows
          o.issues.add part.get.issues
        elif a.value.isNil: unknown.add (n.b - 1, "there is a comma too many in this list")
        elif hasCall(a.value): o.issues.add (a.value.a, "paths inside " &
          (if a.value.kind == nLoop: a.value.text elif a.value.text.len > 0: a.value.text & "()" else: "an expression") &
          " are not read: write them out")
        elif a.value.kind == nIdent and a.value.text notin f.env:
          unknown.add (a.value.a, "'" & a.value.text & "' is not a path list that can be read here")
      if any:
        o.issues.add unknown
        return some(o)
  else: discard

proc names(f: Finder; keys: openArray[string]; call: Node; o: PathObj): HashSet[string] =
  ## Names stated as manifests/latents. A variable of that name counts only if
  ## all of it is in this list: notebooks hold several models.
  var used: HashSet[string]
  for a in o.arrows: used.incl [a.frm, a.to].toHashSet
  for k in keys:
    if k in f.env:
      var names: HashSet[string]
      for e in f.env[k]: names.incl toStr(e)
      if names <= used: result.incl names
  if call != nil:
    for a in call.args:
      if a.name in keys and a.value != nil:
        try:
          for e in eval(a.value, f.env): result.incl toStr(e)
        except NotLiteral: discard

proc addList(f: var Finder; name: string; o: PathObj; stmt, call: Node) =
  f.lists.add PathList(name: name, a: stmt.a, b: stmt.b, arrows: o.arrows, issues: o.issues,
                       first: o.first, tail: o.tail, close: o.close,
                       observed: f.names(["manifests", "manifestVars"], call, o),
                       latent: f.names(["latents", "latentVars"], call, o))

proc scan(f: var Finder; n, stmt: Node; name: string) =
  ## Path lists inside `n`, which is not a list itself.
  if n.isNil or not hasCall(n): return
  case n.kind
  of nLoop:
    f.lists.add PathList(name: (if name.len > 0: name else: "?"), a: stmt.a, b: stmt.b, issues: @[
      (n.a, "paths are built in " & n.text & ": write them out as one flat list")])
  of nCall:
    var direct: PathObj
    var own = false
    for a in n.args:
      let part = f.collect(a.value)
      if part.isSome:
        own = own or hasCall(a.value)
        if isPathCall(a.value): f.sites[^1].inList = true
        if direct.first == 0: direct.first = a.value.a
        direct.tail = a.value.b
        direct.close = n.b - 1
        direct.arrows.add part.get.arrows
        direct.issues.add part.get.issues
    if own: f.addList((if name.len > 0: name else: n.text), direct, stmt, n)
    for a in n.args:
      if a.value != nil and f.collect(a.value).isNone: f.scan(a.value, stmt, name)
    for k in n.kids: f.scan(k, stmt, name)
  of nBinary:
    # m + umxPath(...) + umxPath(...)
    var direct: PathObj
    var found = false
    for k in n.kids:
      let part = f.collect(k)
      if part.isSome:
        found = true
        direct.arrows.add part.get.arrows
        direct.issues.add part.get.issues
      else: f.scan(k, stmt, name)
    if found: f.addList((if name.len > 0: name else: "paths"), direct, stmt, nil)
  else:
    for k in n.kids: f.scan(k, stmt, name)
    for a in n.args: f.scan(a.value, stmt, name)

proc spoil(f: var Finder; n: Node; why: Issue) =
  ## Variables given paths inside a loop: whatever uses them is incomplete.
  if n.isNil: return
  if n.kind == nBinary and n.text in ["<-", "=", "<<-"] and n.kids[0].kind == nIdent and hasCall(n.kids[1]):
    f.objs[n.kids[0].text] = PathObj(issues: @[why])
  for k in n.kids: f.spoil(k, why)

proc statement(f: var Finder; n: Node) =
  if n.kind == nBlock:
    for k in n.kids: f.statement(k)
    return
  var target, rhs: Node
  if n.kind == nBinary and n.text in ["<-", "=", "<<-", ":="]: (target, rhs) = (n.kids[0], n.kids[1])
  elif n.kind == nBinary and n.text in ["->", "->>"]: (target, rhs) = (n.kids[1], n.kids[0])
  if target.isNil or target.kind notin {nIdent, nStr}:
    if n.kind == nLoop and hasCall(n):
      f.spoil(n, (n.a, "its paths are built in " & n.text & ": write them out as one flat list"))
    let o = f.collect(n)
    if o.isSome and n.kind != nIdent and hasCall(n): f.addList("paths", o.get, n, nil)
    else: f.scan((if rhs.isNil: n else: rhs), n, "")
  else:
    let name = target.text
    let o = f.collect(rhs)
    if o.isSome:
      f.objs[name] = o.get
      f.env.del name
      if not isPathCall(rhs) and rhs.kind != nIdent and (o.get.arrows.len > 0 or o.get.issues.len > 0 or name == f.name or "path" in name.toLowerAscii):
        f.addList(name, o.get, n, nil)
    else:
      f.objs.del name
      try: f.env[name] = eval(rhs, f.env)
      except NotLiteral: f.env.del name
      f.scan(rhs, n, name)

proc directives(s: var Source) =
  for c in s.comments:
    if c.text.startsWith(Directive):
      var at = -1
      for i, l in s.lists:
        if l.a <= c.a: at = i
      if at >= 0:
        let words = c.text[Directive.len .. ^1].multiReplace((", ", " ")).splitWhitespace
        if words.len > 0:
          case words[0]
          of "place":
            var i = 1
            while i + 1 < words.len:
              let xy = words[i + 1].split(',')
              try: s.lists[at].places[words[i]] = (parseFloat(xy[0]), parseFloat(xy[1]))
              except ValueError, IndexDefect: s.lists[at].issues.add (c.a, "cannot read '" & words[i] & " " & words[i + 1] & "'")
              i += 2
          of "observed":
            for w in words[1 .. ^1]: s.lists[at].saidObserved.incl w
          of "latent":
            for w in words[1 .. ^1]: s.lists[at].saidLatent.incl w
          else: s.lists[at].issues.add (c.a, "unknown comment '" & c.text & "'")

proc readSource*(text: string; name = ""): Source =
  ## The path lists in `text`. `name` is one to find even if it is empty, c().
  result.text = text
  let code = if hasBlocks(text): rBlocksOnly(text) else: text
  let nodes = parseR(code, result.comments, result.issues)
  var f = Finder(name: name)
  for n in nodes: f.statement(n)
  result.lists = f.lists
  for l in result.lists.mitems: l.line = lineOf(text, l.a)
  result.sites = f.sites
  result.directives()
  for l in result.lists.mitems:
    l.observed = (l.observed + l.saidObserved) - l.saidLatent
    l.latent = (l.latent + l.saidLatent) - l.saidObserved

proc pick*(s: Source; name = ""; line = 0): PathList =
  ## The list to draw: by name, by a line inside it (or the nearest above it),
  ## or the only one there is.
  var hits: seq[PathList]
  if line > 0:
    for l in s.lists:
      if l.line <= line and (name.len == 0 or l.name == name): hits = @[l]
  else:
    for l in s.lists:
      if name.len == 0 or l.name == name: hits.add l
  if hits.len == 1: return hits[0]
  var known: seq[string]
  for l in s.lists: known.add l.name & " (line " & $l.line & ")"
  if s.lists.len == 0: raise newException(ValueError, "no list of umxPath() or mxPath() calls found")
  raise newException(ValueError, (if hits.len == 0: "no such path list" else: "several path lists: choose one with --list or --line") &
                     ": " & known.join(", "))

proc withComments(s: Source; l: PathList; kinds: openArray[string]; items: openArray[(string, seq[string])]): string =
  ## The source with `l`'s `#@` comments of these `kinds` replaced by `items`
  ## (kind, words), just below the list. Nothing else changes.
  var indent = ""
  var i = s.text.rfind('\n', 0, max(0, l.a - 1)) + 1
  while i < l.a and s.text[i] in {' ', '\t'}:
    indent.add s.text[i]
    inc i
  var lines: seq[string]
  for (kind, words) in items:
    var cur = ""
    for w in words:
      if cur.len > 0 and cur.len + w.len > 100:
        lines.add cur
        cur = ""
      if cur.len == 0: cur = indent & Directive & " " & kind
      cur.add " " & w
    if cur.len > 0: lines.add cur
  var next = s.text.len                   # this list's comments end where the next list starts
  for o in s.lists:
    if o.a > l.a: next = min(next, o.a)
  var cut: seq[(int, int)]
  for c in s.comments:
    if c.a >= l.a and c.a < next and c.text.startsWith(Directive):
      let words = c.text[Directive.len .. ^1].splitWhitespace
      if words.len > 0 and words[0] in kinds:
        var a = c.a
        while a > 0 and s.text[a - 1] in {' ', '\t'}: dec a
        let own = a == 0 or s.text[a - 1] == '\n'
        cut.add (a, (if own and c.b < s.text.len: c.b + 1 else: c.b))
  var eol = s.text.find('\n', l.b)
  if eol < 0: eol = s.text.len
  var last = 0
  var inserted = false
  proc copy(to: int; r: var string) =
    if not inserted and to >= eol:
      r.add s.text[last ..< eol]
      if lines.len > 0: r.add "\n" & lines.join("\n")
      r.add s.text[eol ..< to]
      inserted = true
    else: r.add s.text[last ..< to]
  for (a, b) in cut:
    copy(a, result)
    last = b
    if inserted: eol = min(eol, b)
  copy(s.text.len, result)


proc withPlaces*(s: Source; l: PathList; pos: OrderedTable[string, (float, float)]): string =
  ## The source with `l`'s positions set to `pos`.
  var words: seq[string]
  for id, p in pos: words.add id & " " & $int(round(p[0])) & "," & $int(round(p[1]))
  s.withComments(l, ["place"], [("place", words)])

proc withKinds*(s: Source; l: PathList; observed, latent: HashSet[string]): string =
  ## The source with the variables stated observed or latent in comments.
  s.withComments(l, ["observed", "latent"], [("observed", sorted(toSeq(observed))), ("latent", sorted(toSeq(latent)))])
