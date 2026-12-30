#!/bin/bash
# Builds mac/build/sdf.app and mac/build/sdf.saver. With "install", also copies
# the screensaver to ~/Library/Screen Savers.
#
# On Apple silicon, macOS runs screensavers in a process that only takes arm64e or
# x86_64 code, and GHC cannot make arm64e. So the screensaver is built for x86_64,
# by an Intel GHC 9.10.1 in ~/.ghc-x86_64 (or $GHC_X86), and runs under Rosetta.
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
export PATH=${GHC_X86:-$HOME/.ghc-x86_64}/bin:$PATH
stack() { command stack --arch x86_64 --system-ghc --no-install-ghc "$@"; }
stack build --only-dependencies sdf:lib
stack exec -- ghc -v1 -O1 -staticlib -i../src -i../native -outputdir "$OUT/haskell" -o "$OUT/haskell/libsaver.a" Saver.hs
INCLUDE=$(dirname "$(find "$(stack exec -- ghc --print-libdir)/.." -name Rts.h | head -1)")
clang -arch x86_64 -bundle -fobjc-arc -O2 -mmacosx-version-min=12.0 -I"$INCLUDE" SdfView.m "$OUT/haskell/libsaver.a" \
  -framework ScreenSaver -framework Cocoa -framework OpenGL -framework Security -liconv -lffi -Wl,-dead_strip -o "$SAVER/Contents/MacOS/sdf"
plist sdf saver BNDL "<key>NSPrincipalClass</key><string>SdfView</string>" > "$SAVER/Contents/Info.plist"
codesign --force --sign - "$SAVER"

if [ "${1:-}" = install ]; then
  mkdir -p "$HOME/Library/Screen Savers"
  rm -rf "$HOME/Library/Screen Savers/sdf.saver"
  cp -R "$SAVER" "$HOME/Library/Screen Savers/"
  echo "Installed. Choose sdf in System Preferences > Desktop & Screen Saver."
fi
