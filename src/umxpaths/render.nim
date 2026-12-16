## A drawing as SVG text or a PNG file.
import std/strutils
import pixie
import drawing

const FontData = staticRead("fonts/DejaVuSans.ttf")
var face {.threadvar.}: Typeface

proc font*(size: float; colour = "#000000"): Font =
  if face.isNil: face = parseTtf(FontData)
  result = newFont(face)
  result.size = size.float32
  result.paint.color = parseHtmlColor(colour)

proc textWidth*(text: string; size: float): float = font(size).layoutBounds(text).x.float

const Margin = 16.0

proc n(x: float): string =
  result = formatFloat(x, ffDecimal, 2)
  result = result.strip(leading = false, chars = {'0'}).strip(leading = false, chars = {'.'})
  if result in ["", "-", "-0"]: result = "0"

proc esc(s: string): string = s.multiReplace(("&", "&amp;"), ("<", "&lt;"), (">", "&gt;"), ("\"", "&quot;"))

proc toSvg*(d: Drawing): string =
  let (w, h) = (d.x1 - d.x0 + 2 * Margin, d.y1 - d.y0 + 2 * Margin)
  result = "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"" & n(w) & "\" height=\"" & n(h) & "\" viewBox=\"" &
    [n(d.x0 - Margin), n(d.y0 - Margin), n(w), n(h)].join(" ") & "\" font-family=\"DejaVu Sans, Verdana, sans-serif\">\n"
  result.add "<rect x=\"" & n(d.x0 - Margin) & "\" y=\"" & n(d.y0 - Margin) & "\" width=\"" & n(w) & "\" height=\"" &
    n(h) & "\" fill=\"#ffffff\"/>\n"
  for s in d.shapes:
    let style = " fill=\"" & (if s.fill.len > 0: s.fill else: "none") & "\"" &
      (if s.stroke.len > 0: " stroke=\"" & s.stroke & "\" stroke-width=\"" & n(s.width) & "\" stroke-linejoin=\"round\"" else: "")
    case s.kind
    of skEllipse:
      result.add "<ellipse cx=\"" & n(s.pts[0].x) & "\" cy=\"" & n(s.pts[0].y) & "\" rx=\"" & n(s.pts[1].x) &
        "\" ry=\"" & n(s.pts[1].y) & "\"" & style & "/>\n"
    of skPoly:
      var p: seq[string]
      for q in s.pts: p.add n(q.x) & "," & n(q.y)
      result.add "<polygon points=\"" & p.join(" ") & "\"" & style & "/>\n"
    of skCurve:
      result.add "<path d=\"M" & n(s.pts[0].x) & " " & n(s.pts[0].y) & " C" & n(s.pts[1].x) & " " & n(s.pts[1].y) & " " &
        n(s.pts[2].x) & " " & n(s.pts[2].y) & " " & n(s.pts[3].x) & " " & n(s.pts[3].y) & "\"" & style & "/>\n"
    of skText:
      result.add "<text x=\"" & n(s.pts[0].x) & "\" y=\"" & n(s.pts[0].y + s.size * 0.36) & "\" font-size=\"" &
        n(s.size) & "\" text-anchor=\"middle\" fill=\"" & s.fill & "\">" & esc(s.text) & "</text>\n"
  result.add "</svg>\n"

proc paint*(img: Image; shapes: openArray[Shape]; at: Mat3) =
  proc v(p: Pt): Vec2 = vec2(p.x.float32, p.y.float32)
  for s in shapes:
    var path = newPath()
    case s.kind
    of skEllipse: path.ellipse(v(s.pts[0]), s.pts[1].x.float32, s.pts[1].y.float32)
    of skPoly:
      path.moveTo(v(s.pts[0]))
      for i in 1 ..< s.pts.len: path.lineTo(v(s.pts[i]))
      path.closePath()
    of skCurve:
      path.moveTo(v(s.pts[0]))
      path.bezierCurveTo(v(s.pts[1]), v(s.pts[2]), v(s.pts[3]))
    of skText:
      let f = font(s.size, s.fill)
      let b = f.layoutBounds(s.text)
      img.fillText(f.typeset(s.text), at * translate(v(s.pts[0]) - b / 2))
    if s.kind != skText:
      if s.fill.len > 0: img.fillPath(path, parseHtmlColor(s.fill), at)
      if s.stroke.len > 0: img.strokePath(path, parseHtmlColor(s.stroke), at, s.width.float32, lineJoin = RoundJoin)

proc toImage*(d: Drawing; scale = 2.0): Image =
  let (w, h) = (d.x1 - d.x0 + 2 * Margin, d.y1 - d.y0 + 2 * Margin)
  result = newImage(max(1, int(w * scale)), max(1, int(h * scale)))
  result.fill(rgba(255, 255, 255, 255))
  result.paint(d.shapes, pixie.scale(vec2(scale.float32, scale.float32)) *
                         translate(vec2((Margin - d.x0).float32, (Margin - d.y0).float32)))

proc save*(d: Drawing; file: string; scale = 2.0) =
  if file.toLowerAscii.endsWith(".svg"): writeFile(file, d.toSvg)
  elif file.toLowerAscii.endsWith(".png"): d.toImage(scale).writeFile(file)
  else: raise newException(ValueError, "the picture's name must end in .png or .svg: " & file)
