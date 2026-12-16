## Changes to a path list, made in its source text. Every change is read back:
## if the model in the new text is not exactly the one meant, the change is
## refused (EditError) and the text stays as it was. Calls that are not
## touched keep the way they were written.
import std/[strutils, math, tables, sets, sequtils, algorithm, options]
import arrows, flat, pathlists, rparse

type
  EditError* = object of ValueError
  Key* = tuple[frm, to: string; heads: int]    ## an arrow; two-headed ones have their ends sorted
  Model* = object
    src*: Source
    list*: PathList
    nth: int                                   ## which of the lists with this name

proc key*(a: Arrow): Key =
  if a.heads == 2 and a.to < a.frm: (a.to, a.frm, 2) else: (a.frm, a.to, a.heads)

proc text*(m: Model): string = m.src.text

proc refuse(msg: string) {.noreturn.} = raise newException(EditError, msg)

proc openModel*(text: string; name = ""; line = 0): Model =
  result.src = readSource(text, name)
  result.list = result.src.pick(name, line)
  if result.list.issues.len > 0:
    let i = result.list.issues[0]
    refuse(result.list.name & ", line " & $lineOf(text, i.at) & ": " & i.msg)
  for l in result.src.lists:
    if l.name == result.list.name and l.a < result.list.a: inc result.nth

proc reread*(m: Model; text: string): Model =
  ## The same list in changed text.
  result = Model(src: readSource(text, m.list.name), nth: m.nth)
  var n = 0
  for l in result.src.lists:
    if l.name == m.list.name:
      if n == m.nth:
        if l.issues.len > 0: refuse("line " & $lineOf(text, l.issues[0].at) & ": " & l.issues[0].msg)
        result.list = l
        return
      inc n
  refuse("the list " & m.list.name & " is no longer in the file")

proc canon(arrows: seq[Arrow]; labels = true): seq[string] =
  ## What the arrows mean, whatever calls they come from: no start is 0, and
  ## bounds on a fixed path say nothing.
  proc n(x: float; unset: string): string = (if classify(x) == fcNan: unset elif x == 0: "0.0" else: $x)
  for a in settled(arrows):
    let k = key(a)
    result.add [k.frm, k.to, $k.heads, $a.free, n(a.value, "0.0"), (if labels: a.label else: ""),
                (if a.free: n(a.lbound, "") else: ""), (if a.free: n(a.ubound, "") else: "")].join("\t")
  result.sort()

proc checked(m: Model; text: string; want: seq[Arrow]; labels = true): Model =
  result = m.reread(text)
  if canon(result.list.arrows, labels) != canon(want, labels):
    refuse("the code here is written in a way this change cannot be made in safely: edit it by hand")

proc arrows*(m: Model): seq[Arrow] = settled(m.list.arrows)

proc find*(m: Model; k: Key): Option[Arrow] =
  for a in m.arrows:
    if key(a) == k: return some(a)

proc variables*(m: Model): seq[string] =
  for a in m.arrows:
    for id in [a.frm, a.to]:
      if id != "one" and id notin result: result.add id

# -- the text ---------------------------------------------------------------------

proc lineStart(s: string; at: int): int = s.rfind('\n', 0, max(0, at - 1)) + 1

proc indentAt(s: string; at: int): string =
  let a = if at > 0: lineStart(s, at) else: 0
  var i = a
  while i < s.len and s[i] in {' ', '\t'}: inc i
  s[a ..< i]

proc skipBlank(s: string; at: int): int =
  ## Past white space and comments.
  result = at
  while result < s.len:
    if s[result] in {' ', '\t', '\r', '\n'}: inc result
    elif s[result] == '#':
      while result < s.len and s[result] != '\n': inc result
    else: break

proc withoutCall(m: Model; s: string; site: Site): string =
  ## The text without a call, its comma, and its line when nothing else is on
  ## it. `s` may differ from the model's text only after the call.
  var (a, b) = (site.a, site.b)
  var comma = -1                               # the last one takes the comma before it along
  let c = skipBlank(s, b)
  if c < s.len and s[c] == ',': b = c + 1
  else:
    var i = a - 1
    var k = m.src.comments.high
    while i >= 0:
      while k >= 0 and m.src.comments[k].a > i: dec k
      if k >= 0 and i < m.src.comments[k].b: i = m.src.comments[k].a - 1
      elif s[i] in {' ', '\t', '\r', '\n'}: dec i
      else: break
    if i >= 0 and s[i] == ',': comma = i
  let start = if a > 0: lineStart(s, a) else: 0
  var e = b
  while e < s.len and s[e] in {' ', '\t'}: inc e
  if e < s.len and s[e] == '#':
    while e < s.len and s[e] != '\n': inc e
  if s[start ..< a].strip.len == 0 and (e >= s.len or s[e] == '\n'): (a, b) = (start, min(s.len, e + 1))
  else: b = (if e < s.len and s[e] == '\n': b else: e)
  if comma >= 0: s[0 ..< comma] & s[comma + 1 ..< a] & s[b .. ^1] else: s[0 ..< a] & s[b .. ^1]

proc replaceCalls(m: Model; change: Table[int, seq[string]]): string =
  ## The text with some path calls written anew (none: taken out).
  result = m.text
  for i in sorted(toSeq(change.keys), proc(x, y: int): int = cmp(m.src.sites[y].a, m.src.sites[x].a)):
    let site = m.src.sites[i]
    let calls = change[i]
    if calls.len == 0 and site.inList:
      result = m.withoutCall(result, site)
    else:
      let indent = indentAt(result, site.a)
      let text = if calls.len == 0: "NULL"
                 elif calls.len == 1: calls[0]
                 elif site.inList: calls.join(",\n" & indent)
                 else: "c(\n" & indent & "  " & calls.join(",\n" & indent & "  ") & ")"
      result = result[0 ..< site.a] & text & result[site.b .. ^1]

proc appendCalls(m: Model; calls: seq[string]): string =
  ## The text with more calls at the end of the list.
  let (s, l) = (m.text, m.list)
  if l.close == 0: refuse("this list is not a c() or list(), so nothing can be added to it here")
  if l.tail == 0:                                          # an empty list
    let indent = indentAt(s, l.a)
    return s[0 ..< l.close].strip(leading = false) & "\n" & indent & "  " & calls.join(",\n" & indent & "  ") &
           "\n" & indent & s[l.close .. ^1]
  let sep = ",\n" & indentAt(s, l.tail)
  if skipBlank(s, l.tail) != l.close: return s[0 ..< l.tail] & sep & calls.join(sep) & s[l.tail .. ^1]
  var e = l.close                                          # a comment after the last call stays with it
  while e > l.tail and s[e - 1] in {' ', '\t', '\r', '\n'}: dec e
  s[0 ..< l.tail] & "," & s[l.tail ..< e] & sep[1 .. ^1] & calls.join(sep) & s[e .. ^1]

# -- changes ------------------------------------------------------------------------

proc setArrow*(m: Model; k: Key; to: Arrow): Model =
  ## Give the arrow `k` the value, label, bounds and freedom of `to`.
  var want = m.arrows
  var i = -1
  for j, a in want:
    if key(a) == k: i = j
  if i < 0: refuse("no such path")
  let old = want[i]
  want[i] = Arrow(frm: old.frm, to: old.to, heads: old.heads, free: to.free, value: to.value, label: to.label,
                  lbound: to.lbound, ubound: to.ubound, call: old.call)
  var mine: seq[Arrow]
  var odd = -1
  for a in m.list.arrows:
    if a.call == old.call:
      if key(a) == k: (odd = mine.len; mine.add want[i])
      else: mine.add a
  m.checked(m.replaceCalls({old.call: callsFor(mine, odd)}.toTable), want)

proc deleteArrows*(m: Model; gone: HashSet[Key]): Model =
  var rest: Table[int, seq[Arrow]]
  for a in m.list.arrows:
    if key(a) in gone: rest[a.call] = @[]
  for a in m.list.arrows:
    if a.call in rest and key(a) notin gone: rest[a.call].add a
  var change: Table[int, seq[string]]
  for i, left in rest: change[i] = callsFor(left)
  m.checked(m.replaceCalls(change), m.arrows.filterIt(key(it) notin gone))

proc addCalls*(m: Model; calls: seq[string]): Model =
  let more = readSource("x <- c(" & calls.join(", ") & ")").pick().arrows
  m.checked(m.appendCalls(calls), m.arrows & more)

proc addArrow*(m: Model; a: Arrow): Model = m.addCalls(@[flatCall(a)])

proc checkName*(m: Model; id: string) =
  const letters = {'a'..'z', 'A'..'Z', '.'}
  if id.len == 0 or id[0] notin letters or not id.allCharsInSet(letters + Digits + {'_'}):
    refuse("a name starts with a letter and has letters, digits, '.' and '_' only")
  if id == "one": refuse("'one' is the constant")
  if id in m.variables: refuse("there is already a variable " & id)

proc addVariable*(m: Model; id: string; observed = false): Model =
  ## A new variable: a latent standardised (v1m0), an observed one with its
  ## mean and variance free (v.m.).
  m.checkName(id)
  if not observed: return m.addCalls(@["umxPath(v1m0 = \"" & id & "\")"])
  result = m.addCalls(@["umxPath(v.m. = \"" & id & "\")"])
  result = result.reread(result.src.withKinds(result.list, result.list.saidObserved + [id].toHashSet, result.list.saidLatent - [id].toHashSet))

proc addDefinition*(m: Model; column: string): Model =
  m.checkName("def_" & column)
  m.addCalls(@["umxPath(defn = \"" & column & "\")"])

proc setObserved*(m: Model; observed, latent: HashSet[string]): Model =
  ## State these as observed / latent, next to what is stated already.
  let text = m.src.withKinds(m.list, (m.list.saidObserved + observed) - latent, (m.list.saidLatent + latent) - observed)
  m.checked(text, m.arrows)

proc setPlaces*(m: Model; pos: OrderedTable[string, (float, float)]): Model =
  m.checked(m.src.withPlaces(m.list, pos), m.arrows)

proc deleteVariables*(m: Model; ids: HashSet[string]): Model =
  var gone: HashSet[Key]
  for a in m.arrows:
    if a.frm in ids or a.to in ids: gone.incl key(a)
  result = m.deleteArrows(gone)
  if (ids * (m.list.saidObserved + m.list.saidLatent)).len > 0:
    result = result.reread(result.src.withKinds(result.list, m.list.saidObserved - ids, m.list.saidLatent - ids))

proc rename*(m: Model; id, to: string): Model =
  ## Rename a variable wherever the list's calls name it. For a definition
  ## variable (def_age) the data column changes with it.
  if to == id: return m
  m.checkName(to)
  let isDef = id.startsWith("def_")
  if isDef and not to.startsWith("def_"): refuse("a definition variable is called def_<column>")
  var spans: HashSet[(int, int)]
  for a in m.list.arrows: spans.incl (m.src.sites[a.call].a, m.src.sites[a.call].b)
  var text = m.text
  for (a, b) in sorted(toSeq(spans), Descending):
    var comments: seq[Comment]
    var issues: seq[Issue]
    let call = m.text[a ..< b]
    let toks = tokenize(call, comments, issues)
    let defn = toks.anyIt(it.kind == tkIdent and it.text == "defn")
    for i in countdown(toks.high, 0):
      let t = toks[i]
      if t.kind == tkStr:
        let quote = call[t.a]
        if t.text == id: text = text[0 ..< a + t.a] & quote & to & quote & text[a + t.b .. ^1]
        elif isDef and defn and t.text == id[4 .. ^1]: text = text[0 ..< a + t.a] & quote & to[4 .. ^1] & quote & text[a + t.b .. ^1]
        elif isDef and t.text == "data." & id[4 .. ^1]: text = text[0 ..< a + t.a] & quote & "data." & to[4 .. ^1] & quote & text[a + t.b .. ^1]
  proc name(x: string): string = (if x == id: to else: x)
  var want = m.arrows
  for a in want.mitems: (a.frm, a.to) = (name(a.frm), name(a.to))
  result = m.checked(text, want, labels = false)
  var pos: OrderedTable[string, (float, float)]
  for v, p in m.list.places: pos[name(v)] = p
  if pos.len > 0: result = result.reread(result.src.withPlaces(result.list, pos))
  result = result.reread(result.src.withKinds(result.list, toSeq(m.list.saidObserved).mapIt(name(it)).toHashSet,
                                              toSeq(m.list.saidLatent).mapIt(name(it)).toHashSet))
