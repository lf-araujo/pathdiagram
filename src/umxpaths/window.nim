## The canvas in a window, drawn by Pixie into siwin's pixel buffer.
import std/[os, times, strutils]
import pixie
import siwin
import siwin/colorutils
import canvas

proc keyName(k: Key): string =
  case k
  of Key.enter: "enter"
  of Key.escape: "escape"
  of Key.tab: "tab"
  of Key.backspace: "backspace"
  of Key.del: "delete"
  of Key.left: "left"
  of Key.right: "right"
  of Key.up: "up"
  of Key.down: "down"
  of Key.home: "home"
  of Key.End: "end"
  of Key.pageUp: "pageup"
  of Key.pageDown: "pagedown"
  of Key.a .. Key.z: ($k).toLowerAscii
  else: ""

proc held(w: Window; modifiers: set[ModifierKey] = {}): tuple[ctrl, shift: bool] =
  ## Ctrl (Cmd on macOS) and Shift. The keys held down are asked as well: on
  ## Windows siwin leaves the modifiers of a key event empty.
  let down = w.keyboard.pressed
  result.ctrl = ModifierKey.control in modifiers + w.keyboard.modifiers or Key.lcontrol in down or Key.rcontrol in down
  when defined(macosx): result.ctrl = result.ctrl or ModifierKey.system in modifiers + w.keyboard.modifiers
  result.shift = ModifierKey.shift in modifiers + w.keyboard.modifiers or Key.lshift in down or Key.rshift in down

proc present(c: var Canvas; img: var Image; w: Window) =
  let buf = w.pixelBuffer
  if buf.data != nil and buf.size.x > 0 and buf.size.y > 0:
    if img.isNil or img.width != buf.size.x or img.height != buf.size.y: img = newImage(buf.size.x, buf.size.y)
    c.paint(img, max(1.0, w.uiScale.float))
    let dst = cast[ptr UncheckedArray[uint8]](buf.data)
    # macOS wants red first, the others blue first
    let redFirst = buf.format in {PixelBufferFormat.rgba_32bit, PixelBufferFormat.rgbx_32bit, PixelBufferFormat.rgbu_32bit}
    for i, p in img.data:
      (dst[4 * i], dst[4 * i + 1], dst[4 * i + 2], dst[4 * i + 3]) =
        if redFirst: (p.r, p.g, p.b, 255'u8) else: (p.b, p.g, p.r, 255'u8)

proc title(c: Canvas): string =
  if c.file.len > 0: "Path diagram: " & extractFilename(c.file) else: "Path diagram"

proc showOnce(c: var Canvas; globals: SiwinGlobals; size: IVec2): IVec2 =
  ## One window, until it is closed. The system's close button cannot be
  ## refused, so unsaved changes open it again with the question.
  let state = addr c
  var img: Image
  var lastPress = 0.0
  var lastAt: (float, float)
  var looked = epochTime()
  var last = size
  var title = c.title
  let w = globals.newSoftwareRenderingWindow(size = size, title = title, class = "pathdiagram")
  proc at(v: Vec2): (float, float) =
    let s = max(1.0, w.uiScale.float)
    (v.x.float / s, v.y.float / s)
  proc after() =
    if state[].title != title:
      title = state[].title
      w.title = title
    if state.done: w.close()
    elif state.stale: w.redraw()
  w.eventsHandler = WindowEventsHandler(
    onResize: proc(e: ResizeEvent) =
      let s = max(1.0, w.uiScale.float)
      if e.size.x > 0 and e.size.y > 0:
        last = e.size
        state[].resize(e.size.x.float / s, e.size.y.float / s)
        after(),
    onRender: proc(e: RenderEvent) = state[].present(img, w),
    onMouseMove: proc(e: MouseMoveEvent) =
      state[].mouseMove(at(e.pos))
      after(),
    onMouseButton: proc(e: MouseButtonEvent) =
      let p = at(w.mouse.pos)
      if e.button in {MouseButton.left, MouseButton.middle, MouseButton.right}:
        if e.pressed:
          let now = epochTime()
          let double = e.button == MouseButton.left and now - lastPress < 0.4 and abs(p[0] - lastAt[0]) + abs(p[1] - lastAt[1]) < 6
          (lastPress, lastAt) = ((if double: 0.0 else: now), p)      # a third click starts anew
          state[].mouseDown(p, shift = w.held.shift, double = double, pan = e.button != MouseButton.left)
        else: state[].mouseUp(p)
        after(),
    onScroll: proc(e: ScrollEvent) =
      state[].scroll(at(w.mouse.pos), clamp(e.delta, -3.0, 3.0))
      after(),
    onKey: proc(e: KeyEvent) =
      if e.pressed and not e.generated:
        let name = keyName(e.key)
        let (ctrl, shift) = w.held(e.modifiers)
        if name.len > 0: state[].key(name, ctrl = ctrl, shift = shift)
        after(),
    onTextInput: proc(e: TextInputEvent) =
      if not w.held.ctrl: state[].typed(e.text)
      after(),
    onTick: proc(e: TickEvent) =
      if epochTime() - looked > 0.7:
        looked = epochTime()
        state[].watch()
        after())
  w.firstStep(makeVisible = true)
  while w.opened:
    w.step()
    if not state.stale: sleep(4)
  last

proc edit*(c: var Canvas) =
  let globals = newSiwinGlobals()
  var size = ivec2(1280, 820)
  while not c.done:
    size = c.showOnce(globals, size)
    if not c.done: c.requestClose()
