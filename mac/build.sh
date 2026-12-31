#!/bin/bash
# Builds mac/build/sdf.app and mac/build/sdf.saver. With "install", also copies
# the screensaver to ~/Library/Screen Savers.
set -euo pipefail
cd "$(dirname "$0")"
OUT=$PWD/build
mkdir -p "$OUT/haskell"

plist() { # name, type, executable, extra
  cat <<XML
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
  <key>CFBundleName</key><string>$1</string>
  <key>CFBundleIdentifier</key><string>org.sdf.$2</string>
  <key>CFBundlePackageType</key><string>$3</string>
  <key>CFBundleExecutable</key><string>sdf</string>
  <key>CFBundleVersion</key><string>1</string>
  <key>CFBundleShortVersionString</key><string>1.0</string>
  <key>LSMinimumSystemVersion</key><string>12.0</string>
  $4
</dict></plist>
XML
}

echo "== sdf.app"
(cd .. && stack build sdf:exe:sdf-app)
APP=$OUT/sdf.app
rm -rf "$APP"
mkdir -p "$APP/Contents/MacOS"
cp "$(cd .. && stack path --local-install-root)/bin/sdf-app" "$APP/Contents/MacOS/sdf"
plist sdf app APPL "<key>NSHighResolutionCapable</key><true/>" > "$APP/Contents/Info.plist"
codesign --force --sign - "$APP"

echo "== sdf.saver"
SAVER=$OUT/sdf.saver
rm -rf "$SAVER"
mkdir -p "$SAVER/Contents/MacOS"
stack exec -- ghc -v1 -O1 -i../src -outputdir "$OUT/haskell" -o "$SAVER/Contents/MacOS/generator" Generator.hs
strip "$SAVER/Contents/MacOS/generator"
# arm64e for Apple silicon; see SdfView.m
ARCH=$(uname -m | sed 's/^arm64$/arm64e/')
clang -arch "$ARCH" -bundle -fobjc-arc -O2 -mmacosx-version-min=12.0 SdfView.m \
  -framework ScreenSaver -framework Cocoa -framework OpenGL -o "$SAVER/Contents/MacOS/sdf"
plist sdf saver BNDL "<key>NSPrincipalClass</key><string>SdfView</string>" > "$SAVER/Contents/Info.plist"
codesign --force --sign - "$SAVER/Contents/MacOS/generator"
codesign --force --sign - "$SAVER"

if [ "${1:-}" = install ]; then
  mkdir -p "$HOME/Library/Screen Savers"
  rm -rf "$HOME/Library/Screen Savers/sdf.saver"
  cp -R "$SAVER" "$HOME/Library/Screen Savers/"
  echo "Installed. Choose sdf in System Preferences > Desktop & Screen Saver."
fi
