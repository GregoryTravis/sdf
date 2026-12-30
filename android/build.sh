#!/bin/bash
# Builds android/build/sdf.apk. Needs ghc-wasm (9.10) in ~/.ghc-wasm, the Android
# SDK (platforms;android-35 and build-tools;35.0.0), and a JDK (17 or later).
set -euo pipefail
cd "$(dirname "$0")"

SDK=${ANDROID_HOME:-$HOME/Library/Android/sdk}
TOOLS=$SDK/build-tools/35.0.0
PLATFORM=$SDK/platforms/android-35/android.jar
WASM=$HOME/.ghc-wasm
GHC=$WASM/wasm32-wasi-ghc/bin/wasm32-wasi
OUT=$PWD/build
SHIM_VERSION=0.4.2
SHIM_SHA256=9c0281520d0e99f027ec7c1c79b4036c0f8168ed9bf98aba19db4737a1333782

mkdir -p "$OUT"

echo "== generator"
(
  set +u; . "$WASM/env"; set -u
  # Not the wasm32-wasi-cabal wrapper: its unnormalized paths break package installs.
  CABAL_DIR=$WASM/.cabal "$WASM/cabal/bin/cabal" build -v1 --builddir="$PWD/../dist-newstyle" \
    --with-compiler="$GHC-ghc" --with-hc-pkg="$GHC-ghc-pkg" --with-hsc2hs="$GHC-hsc2hs" --with-haddock="$GHC-haddock" \
    exe:sdf-wasm
)
WASM_FILE=$(ls -t $(find ../dist-newstyle/build/wasm32-wasi -name sdf-wasm.wasm) | head -1)

echo "== assets"
if [ ! -d "$OUT/shim-$SHIM_VERSION" ]; then
  curl -fsSL "https://registry.npmjs.org/@bjorn3/browser_wasi_shim/-/browser_wasi_shim-$SHIM_VERSION.tgz" -o "$OUT/shim.tgz"
  echo "$SHIM_SHA256  $OUT/shim.tgz" | shasum -a 256 -c -
  mkdir "$OUT/shim-$SHIM_VERSION"
  tar xzf "$OUT/shim.tgz" -C "$OUT/shim-$SHIM_VERSION" --strip-components=1
fi
rm -rf "$OUT/assets" "$OUT/classes" "$OUT/dex"
mkdir -p "$OUT/assets/wasi" "$OUT/classes" "$OUT/dex"
cp assets/* ../web/render.js ../web/twgl-full.module.js "$OUT/assets/"
cp "$OUT/shim-$SHIM_VERSION"/dist/*.js "$OUT/shim-$SHIM_VERSION"/LICENSE-MIT "$OUT/assets/wasi/"
"$WASM/nodejs/bin/node" "$WASM/wasm32-wasi-ghc/lib/post-link.mjs" -i "$WASM_FILE" -o "$OUT/assets/jsffi.js"
"$WASM/wasi-sdk/bin/llvm-strip" -o "$OUT/assets/sdf.wasm" "$WASM_FILE"

echo "== apk"
"$TOOLS/aapt2" compile --dir res -o "$OUT/res.zip"
"$TOOLS/aapt2" link -o "$OUT/unaligned.apk" -I "$PLATFORM" --manifest AndroidManifest.xml -A "$OUT/assets" "$OUT/res.zip"
javac -nowarn --release 11 -classpath "$PLATFORM" -d "$OUT/classes" src/org/sdf/*.java
"$TOOLS/d8" --release --min-api 26 --lib "$PLATFORM" --output "$OUT/dex" "$OUT"/classes/org/sdf/*.class
(cd "$OUT/dex" && zip -q ../unaligned.apk classes.dex)
"$TOOLS/zipalign" -f 4 "$OUT/unaligned.apk" "$OUT/aligned.apk"
# Android only installs an update signed with the same key, so this one is kept.
KEY=$HOME/.android/sdf.keystore
if [ ! -f "$KEY" ]; then
  keytool -genkeypair -keystore "$KEY" -storepass android -keypass android -alias sdf \
    -keyalg RSA -keysize 2048 -validity 10000 -dname "CN=sdf"
fi
"$TOOLS/apksigner" sign --ks "$KEY" --ks-pass pass:android --out "$OUT/sdf.apk" "$OUT/aligned.apk"
rm "$OUT/unaligned.apk" "$OUT/aligned.apk"
ls -lh "$OUT/sdf.apk"
