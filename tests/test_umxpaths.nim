## Reading, writing back, positions and pictures. The rules of umxPath() and
## mxPath() themselves are checked against umx by tests/compare_umx.R.
import std/[os, strutils, tables, math, sets]
import umxpaths/[pathlists, rparse, arrows, flat, drawing, render, editing]

const Ace = """
paths <- c(# one twin
  umxPath(v1m0 = c("a1", "e1")),
  umxPath("a1", to = "X", values = .6, labels = "a"),   # genetic
  mxPath(from="e1",to=c("X"), free=c(TRUE), value=c(.5) , arrows=1, label=c("e") ),
  umxPath(v0m. = "X")
)
"""

proc only(code: string): PathList = readSource(code).pick()
proc sameModel(a, b: seq[Arrow]): bool = arrowTable(settled(a)) == arrowTable(settled(b))

block reads_names_values_and_labels:
  let l = only(Ace)
  doAssert l.name == "paths" and l.issues.len == 0
  doAssert l.arrows.len == 8, $l.arrows.len
  doAssert l.arrows[4].label == "a" and l.arrows[4].value == 0.6 and l.arrows[4].free
  doAssert l.arrows[5].label == "e" and l.arrows[5].value == 0.5

block flat_list_reads_back_the_same:
  let l = only(Ace)
  let text = flatList(l.arrows, "p")
  doAssert "umxPath(v1m0 = c(\"a1\", \"e1\"))" in text, text
  doAssert flatList(only(text).arrows, "p") == text     # stable from then on

block named_paths_vectors_and_arithmetic:
  let l = only("g <- paste0('g', 1:3)\nload <- mxPath(from = 'F', to = g, values = sqrt(0.25), labels = rep('l', 3))\n" &
               "m <- list(load, umxPath(var = g[2:3], values = 1/2))")
  doAssert l.name == "m" and l.arrows.len == 5 and l.arrows[2].to == "g3" and l.arrows[0].value == 0.5

block what_needs_r_is_reported_not_guessed:
  let l = only("p <- c(umxPath('a', to = 'b'), umxPath('a', to = names(df)))")
  doAssert l.issues.len == 1 and "names()" in l.issues[0].msg and l.arrows.len == 1
  let loop = readSource("p <- list()\nfor (i in 1:3) {\n  p <- c(p, umxPath(paste0('a', i), to = 'x'))\n}\nm <- c(p, umxPath('a', to = 'b'))")
  for l in loop.lists: doAssert l.issues.len > 0 and "loop" in l.issues[0].msg, $l
  doAssert loop.lists[^1].name == "m"

block bad_code_is_survived:
  for s in ["p <- c(umxPath('a', to = 'b')", "x <- 'open", "p <- c(umxPath())", "umxPath(from = )", ")))", "p <- c(umxPath('a', to='b'),)",
            "f <- \\(x) x + 1\np <- c(umxPath('a', to = 'b'))", "if (a) {\n} else b\n%% 3", "p <- c(mxPath('a', 'b', arrows = -1))", "#@ place a"]:
    let src = readSource(s)
    for l in src.lists: discard draw(l, defaultOptions(), textWidth)

block org_blocks_only:
  let org = "* H\numxPath('no', to = 'no')\n#+begin_src R :session a\n" & Ace & "#+end_src\n#+begin_src python\nx = umxPath(1)\n#+end_src\n"
  let s = readSource(org)
  doAssert s.lists.len == 1 and s.lists[0].line == 4

block places_are_written_read_and_replaced:
  let s = readSource(Ace & "x <- 1\n")
  let d = draw(s.pick(), defaultOptions(), textWidth)
  let once = s.withPlaces(s.pick(), d.places)
  doAssert once.startsWith(Ace) and once.endsWith("x <- 1\n") and "#@ place" in once, once
  let again = readSource(once)
  doAssert again.pick().places.len == d.vars.len
  doAssert again.withPlaces(again.pick(), again.pick().places) == once        # nothing drifts
  let moved = once.replace("#@ place", "#@ place X 500,500\n#@ place")
  let m = draw(readSource(moved.replace(" X ", " X2 ").replace("place X2 500", "place X 500")).pick(), defaultOptions(), textWidth)
  for v in m.vars:
    if v.id == "X": doAssert v.x == 500 and v.y == 500

block shapes_follow_ram_conventions:
  let d = draw(only(Ace & "#@ observed X"), defaultOptions(), textWidth)
  for v in d.vars:
    doAssert v.kind == (case v.id
                        of "X": vkObserved
                        of "one": vkOne
                        else: vkLatent)
  # fastsem's carrier of definition variables is left out, its columns become diamonds
  let c = draw(only("p <- c(umxPath(means='k', fixedAt=1), umxPath(var=c('k','x'), fixedAt=0), " &
                    "umxPath('k', to='x', free=FALSE, labels='data.age'), umxPath('x', to='y', labels='b'))"), defaultOptions(), textWidth)
  doAssert c.vars.len == 2 and c.vars[0].kind == vkDef and c.vars[0].caption == "age"

block pictures:
  let dir = getTempDir() / "wkb_test_pathdiagram"
  removeDir(dir)
  createDir(dir)
  let org = "#+begin_src R\n" & Ace & "#+end_src\n\n* Next\n"
  let r = drawList(org, 5, dir / "nb.org", "png", DrawSettings(show: "auto", means: true))
  doAssert fileExists(dir / "nb-paths.png") and "#+end_src\n\n[[file:nb-paths.png]]\n\n* Next" in r.text, r.text
  doAssert drawList(r.text, 5, dir / "nb.org", "png", DrawSettings(show: "auto", means: true)).text == r.text
  let svg = draw(only("p <- c(umxPath('a', to = 'b', labels = 'x<&y'))"), defaultOptions(), textWidth).toSvg
  doAssert "x&lt;&amp;y" in svg and "NaN" notin svg and "nan" notin svg and "inf" notin svg
  removeDir(dir)

echo "ok"
