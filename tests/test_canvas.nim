## The canvas driven without a window: presses, drags, keys and typed text,
## and what they do to the R code.
import std/[os, strutils, sets, options]
import pixie
import umxpaths/[canvas, chooser, drawing, edits, arrows]

const Code = """
paths <- c(
  umxPath(v1m0 = c("a1", "e1")),                       # standardised
  umxPath(fromEach = c("a1", "e1"), to = "X1", values = .5),
  umxPath(v0m. = "X1")                                 # the phenotype
)
fit <- umxRAM("m", paths)
"""

let dir = getTempDir() / "wkb_test_canvas"
removeDir(dir)
createDir(dir)
let file = dir / "m.R"

proc fresh(code = Code): Canvas =
  writeFile(file, code)
  result = openCanvas(file)
  result.resize(1200, 800)

proc at(c: Canvas; id: string): Pt =
  for v in c.d.vars:
    if v.id == id: return c.toScreen((v.x, v.y))
  doAssert false, "not on the canvas: " & id

proc drag(c: var Canvas; a, b: Pt) =
  c.mouseDown(a)
  c.mouseMove(((a.x + b.x) / 2, (a.y + b.y) / 2))
  c.mouseUp(b)

proc click(c: var Canvas; p: Pt; shift = false; double = false) =
  c.mouseDown(p, shift = shift, double = double)
  c.mouseUp(p)

block moving_changes_only_the_places:
  var c = fresh()
  let before = c.at("X1")
  c.drag(before, (before.x + 100, before.y + 60))
  doAssert c.dirty and c.m.text.startsWith(Code[0 .. Code.find(")\nfit")]) and "#@ place" in c.m.text, c.m.text
  doAssert c.m.text.endsWith("fit <- umxRAM(\"m\", paths)\n")
  let after = c.at("X1")
  doAssert abs(after.x - before.x - 100) <= 10 and abs(after.y - before.y - 60) <= 10
  c.key("z", ctrl = true)
  doAssert c.m.text == Code and not c.dirty
  c.key("y", ctrl = true)
  doAssert c.dirty and abs(c.at("X1").x - after.x) < 1

block drawing_a_path_and_a_covariance:
  var c = fresh()
  let e1 = c.at("e1")
  c.key("c")
  c.drag(c.at("a1"), c.at("e1"))
  doAssert "umxPath(\"a1\", with = \"e1\")" in c.m.text, c.m.text
  doAssert "# the phenotype\n  umxPath(\"a1\", with" in c.m.text          # the comment stays with its call
  doAssert c.at("e1") == e1                                                 # nothing else moves
  doAssert c.arrow == some((frm: "a1", to: "e1", heads: 2))
  c.drag(c.at("a1"), c.at("e1"))
  doAssert "already" in c.msg
  c.key("c")
  c.click(c.at("X1"))                                                       # fixed at 0 until now
  doAssert c.m.find(("X1", "X1", 2)).get.free

block a_new_variable_is_named_at_once:
  var c = fresh()
  c.key("o")
  c.click((900.0, 600.0))
  c.typed("Y_2")
  c.key("enter")
  doAssert "umxPath(v.m. = \"Y_2\")" in c.m.text and "#@ observed Y_2" in c.m.text, c.m.text
  doAssert c.tool == tlSelect and c.picked == ["Y_2"].toHashSet
  for v in c.d.vars:
    if v.id in ["X1", "Y_2"]: doAssert v.kind == vkObserved
  c.key("p")
  c.drag(c.at("X1"), c.at("Y_2"))
  doAssert "umxPath(\"X1\", to = \"Y_2\")" in c.m.text
  doAssert "#@ observed X1 Y_2" in c.m.text                                 # X1 was a square and stays one
  c.key("d")
  c.click((900.0, 200.0))
  c.typed("age")
  c.key("enter")
  doAssert "umxPath(defn = \"age\")" in c.m.text, c.m.text

block editing_an_arrow:
  var c = fresh()
  let (a, b) = (c.at("a1"), c.at("X1"))
  c.click(((a.x + b.x) / 2, (a.y + b.y) / 2), double = true)
  doAssert c.arrow == some((frm: "a1", to: "X1", heads: 1)) and c.focus == 0
  c.typed("load_a")
  c.key("tab")
  for _ in 1 .. 5: c.key("backspace")
  c.typed("0.7")
  c.key("enter")
  let x = c.m.find(("a1", "X1", 1)).get
  doAssert x.label == "load_a" and x.value == 0.7 and x.free
  doAssert c.m.find(("e1", "X1", 1)).get.value == 0.5
  c.key("enter")
  c.key("tab")
  c.typed("abc")
  c.key("enter")
  doAssert "not a number" in c.msg and c.m.find(("a1", "X1", 1)).get.value == 0.7
  c.key("delete")
  doAssert c.m.find(("a1", "X1", 1)).isNone and c.arrow.isNone

block several_at_once:
  var c = fresh()
  c.click(c.at("a1"))
  c.click(c.at("e1"), shift = true)
  doAssert c.picked.len == 2
  let gap = c.at("e1").x - c.at("a1").x
  c.drag(c.at("a1"), (c.at("a1").x + 80, c.at("a1").y))
  doAssert abs(c.at("e1").x - c.at("a1").x - gap) < 11
  c.key("delete")
  doAssert "a1" notin c.m.variables and "v1m0" notin c.m.text and "X1" in c.m.variables, c.m.text

block saving_and_changes_elsewhere:
  var c = fresh()
  c.key("a", ctrl = true)
  c.key("right")
  writeFile(file, Code & "# edited in the editor\n")
  c.watch()
  doAssert c.dirty                                                          # unsaved work is kept
  c.key("s", ctrl = true)
  doAssert "edited in the editor" in readFile(file) and "changed elsewhere" in c.msg
  c.key("r", ctrl = true)
  doAssert not c.dirty and "edited in the editor" in c.m.text
  c.key("a", ctrl = true)
  c.key("right")
  c.key("s", ctrl = true)
  doAssert readFile(file) == c.m.text and not c.dirty
  writeFile(file, c.m.text.replace("\"e1\"", "\"e2\""))
  c.watch()
  doAssert "e2" in c.m.variables                                            # the editor's edit appears

block closing_asks_about_unsaved_changes:
  var c = fresh()
  c.requestClose()
  doAssert c.done
  c = fresh()
  c.key("a", ctrl = true)
  c.key("down")
  c.requestClose()
  doAssert not c.done and c.question == quClose
  c.key("escape")
  doAssert not c.done and c.question == quNone
  c.requestClose()
  c.key("enter")
  doAssert c.done and "#@ place" in readFile(file)

block a_new_file:
  removeFile(file)
  var c = openCanvas(file, "ace")
  c.resize(1000, 700)
  for (tool, x, y, name) in [("l", 200.0, 200.0, "a1"), ("l", 400.0, 200.0, "e1"), ("o", 300.0, 400.0, "X")]:
    c.key(tool)
    c.click((x, y))
    c.typed(name)
    c.key("enter")
  c.key("p")
  c.drag(c.at("a1"), c.at("X"))
  c.drag(c.at("e1"), c.at("X"))
  c.key("s", ctrl = true)
  doAssert readFile(file).startsWith("ace <- c(\n  umxPath(v1m0 = \"a1\"),\n"), readFile(file)
  doAssert openCanvas(file).d.edges.len == 6, readFile(file)
  c.key("a", ctrl = true)
  c.key("delete")
  doAssert c.m.variables.len == 0 and c.m.text.startsWith("ace <- c("), c.m.text   # emptied, still open
  c.key("l")
  c.click((300.0, 300.0))
  doAssert c.m.variables == @["F1"], c.m.text

block names_are_checked:
  var c = fresh()
  for bad in ["", "1x", "a b", "one", "a1", "x\"y"]:
    c.key("escape")
    c.click(c.at("X1"), double = true)
    for _ in 1 .. 3: c.key("backspace")
    c.typed(bad)
    c.key("enter")
    doAssert c.m.text == Code or not c.dirty, bad
    doAssert "X1" in c.m.variables

block painting_anything:
  var c = fresh()
  c.click(c.at("X1"))
  c.paint(newImage(2400, 1600), 2)
  c.resize(50, 30)
  c.paint(newImage(50, 30), 1)
  doAssert not c.stale

proc files(): string =
  ## A folder with one list, two lists, none, an unreadable one and a folder.
  result = dir / "Área"
  removeDir(result)
  createDir(result / "sub")
  writeFile(result / "one.R", Code)
  writeFile(result / "two.org", "#+begin_src R\na <- c(umxPath(\"x\", to = \"y\"))\nb <- c(umxPath(\"x\", to = \"z\"))\n#+end_src\n")
  writeFile(result / "none.R", "x <- 1\n")
  writeFile(result / "notes.txt", "")
  writeFile(result / ".hidden.R", Code)

block choosing_a_file:
  let folder = files()
  var c = chooseFile(folder)
  c.resize(900, 600)
  c.paint(newImage(900, 600), 1)
  c.typed("ONE.r")                                          # part of a name, in any case
  for _ in 1 .. 3: c.key("backspace")
  c.key("down")                                             # none.R, then one.R
  c.key("up")
  c.typed("e.")
  c.key("escape")
  c.typed("one")
  c.key("down")
  c.key("home")
  c.key("enter")
  doAssert not c.choosing and c.file == folder / "one.R" and c.m.text == Code, c.chooser.msg
  # several lists: choose one
  c.key("o", ctrl = true)
  doAssert c.choosing and c.chooser.folder == folder
  c.typed("two")
  c.key("enter")
  doAssert c.choosing and c.chooser.file == folder / "two.org"
  c.paint(newImage(900, 600), 1)
  c.key("down")
  c.key("enter")
  doAssert not c.choosing and c.m.list.name == "b"
  # none in it: say so and stay; escape goes back to what was open
  c.key("o", ctrl = true)
  c.typed("none")
  c.key("enter")
  doAssert c.choosing and "has no list" in c.chooser.msg
  c.key("escape")
  doAssert c.choosing
  c.key("escape")
  doAssert not c.choosing and c.m.list.name == "b"

block unsaved_changes_are_asked_about:
  let folder = files()
  var c = openCanvas(folder / "one.R")
  c.resize(900, 600)
  c.key("a", ctrl = true)
  c.key("right")
  doAssert c.dirty
  let text = c.m.text
  c.key("o", ctrl = true)
  doAssert c.question == quOpen and not c.choosing
  c.key("escape")
  doAssert c.question == quNone and not c.choosing and not c.done
  c.key("o", ctrl = true)
  c.key("enter")                                            # Save
  doAssert c.choosing and not c.done and readFile(folder / "one.R") == text
  c.key("escape")
  c.key("right")
  c.key("o", ctrl = true)
  c.click((450.0, 320.0))                                   # Don't save
  doAssert c.choosing and c.dirty
  c.requestClose()                                          # the window's close button still asks
  doAssert c.question == quClose and not c.choosing and not c.done

block new_files_and_folders:
  let folder = files()
  var c = chooseFile(folder)
  c.resize(900, 600)
  c.typed("brand new")
  c.key("enter")
  doAssert c.file == folder / "brand new.R" and c.m.text == "paths <- c()\n" and not fileExists(c.file)
  doAssert c.save() and fileExists(c.file)
  for (name, first) in [("n.org", "#+begin_src R\npaths <- c(\n"), ("n.Rmd", "```{r}\npaths <- c(\n")]:
    c = chooseFile(folder)
    c.resize(900, 600)
    c.typed(name)
    c.key("enter")
    c.key("l")
    c.click((300.0, 300.0))
    doAssert c.save() and readFile(c.file).startsWith(first), c.m.text
    doAssert openCanvas(c.file).m.variables == @["F1"]
  c = chooseFile(folder)
  c.resize(900, 600)
  c.click((200.0, 148.0), double = true)                    # the first row is the folder `sub`
  doAssert c.chooser.folder == folder / "sub", c.chooser.folder
  c.paint(newImage(900, 600), 1)
  c.key("backspace")
  doAssert c.chooser.folder == folder
  c.key("enter")                                            # the folder we came from is selected
  doAssert c.chooser.folder == folder / "sub"
  c.typed(folder & "/")                                     # a typed path
  doAssert c.chooser.folder == folder and c.chooser.filter == ""
  c.typed(folder / "one.R")
  c.key("enter")
  doAssert c.file == folder / "one.R", c.chooser.msg
  c = chooseFile("")
  for (w, h) in [(40.0, 20.0), (300.0, 200.0), (1500.0, 1000.0)]:
    c.resize(w, h)
    for _ in 1 .. 5: c.scroll((100.0, 200.0), 1)
    c.paint(newImage(int(w), int(h)), 1)
  c.key("escape")
  doAssert c.choosing and not c.done                        # nothing to go back to
  c.requestClose()
  doAssert c.done

when defined(linux):
  block a_file_that_cannot_be_written:
    var c = openCanvas("/proc/no/such.R")
    c.resize(900, 600)
    doAssert not c.save() and "cannot write" in c.msg

removeDir(dir)
echo "ok"
