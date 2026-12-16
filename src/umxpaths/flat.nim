## Writes a model as a flat list of umxPath() calls for one twin: one call per
## arrow, names and labels spelled out, ready for umxTwinMaker() or umxRAM().
import std/[strutils, math, sequtils, tables]
import arrows, values

proc q(s: string): string = "\"" & s.replace("\\", "\\\\").replace("\"", "\\\"") & "\""
proc vec(xs: seq[string]): string =
  if xs.len == 1: q(xs[0]) else: "c(" & xs.mapIt(q(it)).join(", ") & ")"
proc isSet(x: float): bool = classify(x) != fcNan

proc flatCall*(a: Arrow): string =
  ## One arrow as one umxPath() call.
  var lb = a.lbound
  result = "umxPath("
  if a.heads == 1 and a.frm == "one": result.add "means = " & q(a.to)
  elif a.heads == 2 and a.frm == a.to and (lb.isSet or not a.free):
    result.add "var = " & q(a.frm)
    if lb == 0: lb = NaN                              # umxPath(var =) adds it
  elif a.heads == 2: result.add q(a.frm) & ", with = " & q(a.to)
  else: result.add q(a.frm) & ", to = " & q(a.to)
  if a.free:
    if a.value.isSet: result.add ", values = " & fmtNum(a.value)
  elif a.value.isSet: result.add ", fixedAt = " & fmtNum(a.value)
  else: result.add ", free = FALSE"
  if a.label.len > 0: result.add ", labels = " & q(a.label)
  if lb.isSet: result.add ", lbound = " & fmtNum(lb)
  if a.ubound.isSet: result.add ", ubound = " & fmtNum(a.ubound)
  result.add ")"

proc flatCalls*(arrows: seq[Arrow]): seq[string] =
  ## One call per arrow, but umx's words where they fit: v1m0 (standardised),
  ## v0m0 (no variance of its own), defn (definition variable).
  let arrows = settled(arrows)
  var mean: Table[string, int]
  for i, a in arrows:
    if a.heads == 1 and a.frm == "one": mean[a.to] = i
  var done = newSeq[bool](arrows.len)

  proc fixedAt(i: int; x: float): bool =
    let a = arrows[i]
    not a.free and a.label.len == 0 and (a.value == x or (x == 0 and not a.value.isSet)) and not a.ubound.isSet

  var v1m0, v0m0, defn: seq[string]
  for i, a in arrows:
    if a.heads == 2 and a.frm == a.to and a.frm in mean:
      let m = mean[a.frm]
      var fits = true
      if fixedAt(i, 0) and a.frm.startsWith("def_") and arrows[m].label == "data." & a.frm[4 .. ^1] and not arrows[m].free:
        defn.add a.frm[4 .. ^1]
      elif fixedAt(i, 1) and fixedAt(m, 0): v1m0.add a.frm
      elif fixedAt(i, 0) and fixedAt(m, 0): v0m0.add a.frm
      else: fits = false
      if fits:
        done[i] = true
        done[m] = true
  if defn.len > 0: result.add "umxPath(defn = " & vec(defn) & ")"
  if v1m0.len > 0: result.add "umxPath(v1m0 = " & vec(v1m0) & ")"
  if v0m0.len > 0: result.add "umxPath(v0m0 = " & vec(v0m0) & ")"
  for i, a in arrows:
    if not done[i]: result.add flatCall(a)

proc groupCall(arrows: seq[Arrow]): string =
  ## Arrows that share an end as one call, umxPath("a", to = c("x", "y"), ...);
  ## "" when one call cannot say them.
  let a = arrows[0]
  if arrows.len == 1: return flatCall(a)
  proc same(x, y: float): bool = x == y or not (x.isSet or y.isSet)
  let sameFrom = arrows.allIt(it.frm == a.frm)
  if not arrows.allIt(it.heads == 1 and it.free == a.free and same(it.lbound, a.lbound) and same(it.ubound, a.ubound)) or
     not (sameFrom or (a.frm != "one" and arrows.allIt(it.to == a.to and it.frm != "one"))): return ""
  result = "umxPath("
  if a.frm == "one": result.add "means = " & vec(arrows.mapIt(it.to))
  elif sameFrom: result.add q(a.frm) & ", to = " & vec(arrows.mapIt(it.to))
  else: result.add vec(arrows.mapIt(it.frm)) & ", to = " & q(a.to)
  proc number(x: float): string = (if x.isSet: fmtNum(x) else: "NA")
  let values = if arrows.allIt(same(it.value, a.value)): number(a.value) else: "c(" & arrows.mapIt(number(it.value)).join(", ") & ")"
  if not a.free and values != "NA": result.add ", fixedAt = " & values
  else:
    if not a.free: result.add ", free = FALSE"
    if values != "NA": result.add ", values = " & values
  if arrows.anyIt(it.label.len > 0):
    result.add ", labels = c(" & arrows.mapIt(if it.label.len > 0: q(it.label) else: "NA").join(", ") & ")"
  if a.lbound.isSet: result.add ", lbound = " & fmtNum(a.lbound)
  if a.ubound.isSet: result.add ", ubound = " & fmtNum(a.ubound)
  result.add ")"

proc callsFor*(arrows: seq[Arrow]; odd = -1): seq[string] =
  ## What replaces a call after an edit: still one call if one can say it,
  ## else the changed arrow (`odd`) on its own and the rest together, else flat.
  if arrows.len == 0: return
  let all = groupCall(arrows)
  if all.len > 0: return @[all]
  if odd >= 0:
    var rest = arrows
    rest.delete(odd)
    let others = groupCall(rest)
    if others.len > 0: return @[others, flatCall(arrows[odd])]
  flatCalls(arrows)

proc flatList*(arrows: seq[Arrow]; name = "paths"): string =
  name & " <- c(\n  " & flatCalls(arrows).join(",\n  ") & "\n)\n"

proc arrowTable*(arrows: seq[Arrow]): string =
  ## Tab-separated, one arrow a line, for scripts and for checking against umx.
  proc n(x: float): string = (if x.isSet: fmtNum(x) else: "NA")
  result = "from\tto\tarrows\tfree\tvalue\tlabel\tlbound\tubound\n"
  for a in arrows:
    result.add [a.frm, a.to, $a.heads, (if a.free: "TRUE" else: "FALSE"), n(a.value),
                (if a.label.len > 0: a.label else: "NA"), n(a.lbound), n(a.ubound)].join("\t") & "\n"
