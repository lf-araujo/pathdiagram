#!/usr/bin/env bash
# dist/Path Diagram.app from the builds for the two kinds of Mac.
set -euo pipefail
app="dist/Path Diagram.app/Contents"
version=$(sed -n 's/^version *= *"\(.*\)"/\1/p' pathdiagram.nimble)
mkdir -p "$app/MacOS"
lipo -create "$@" -output "$app/MacOS/pathdiagram"
cat > "$app/Info.plist" <<PLIST
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
  <key>CFBundleName</key><string>Path Diagram</string>
  <key>CFBundleIdentifier</key><string>io.github.lf-araujo.pathdiagram</string>
  <key>CFBundleExecutable</key><string>pathdiagram</string>
  <key>CFBundlePackageType</key><string>APPL</string>
  <key>CFBundleShortVersionString</key><string>$version</string>
  <key>CFBundleVersion</key><string>$version</string>
  <key>LSMinimumSystemVersion</key><string>11.0</string>
  <key>NSHighResolutionCapable</key><true/>
</dict></plist>
PLIST
codesign --force --sign - "dist/Path Diagram.app"
