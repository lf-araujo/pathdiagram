version     = "0.1.0"
author      = "Luis Castro-de-Araujo"
description = "Draw and edit the path diagrams of umxPath()/mxPath() lists"
license     = "MIT"
srcDir      = "src"
bin         = @["pathdiagram"]
installExt  = @["nim"]
installDirs = @["umxpaths"]

requires "nim >= 2.0.0"
requires "pixie == 6.1.0"
requires "siwin >= 1.1.2"     # the window

task test, "Reader, writer, positions, pictures and the canvas":
  exec "nim c -r --hints:off --path:src -o:build/test_umxpaths tests/test_umxpaths.nim"
  exec "nim c -r --hints:off --path:src -o:build/test_canvas tests/test_canvas.nim"
