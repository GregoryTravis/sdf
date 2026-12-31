# Everything can be built from here; "make" lists the commands.
#
# You need ghcup (https://www.haskell.org/ghcup/), Xcode, and for Android a JDK, 17 or
# later. The Android compilers are downloaded when first needed, into .tools, which
# "make clean-tools" deletes. Nothing is installed anywhere else, except that stack
# keeps GHC and Haskell packages in your home folder as it does for any project.

SHELL := /bin/bash
TOOLS := $(CURDIR)/.tools
WASM := $(TOOLS)/ghc-wasm
SDK := $(TOOLS)/android-sdk
APK := android/build/sdf.apk

GHC_VERSION := 9.10.1
WASM_COMMIT := f82e579926cf0933eeaa094787b6a7a6cfc3c369
JQ_URL := https://github.com/jqlang/jq/releases/download/jq-1.8.1/jq-macos-arm64
JQ_SHA256 := a9fe3ea2f86dfc72f6728417521ec9067b343277152b114f4e98d8cb0e263603
SDK_URL := https://dl.google.com/android/repository/commandlinetools-mac_arm64-17093898_latest.zip

.PHONY: help all server app saver android phone tools ghc wasm sdk clean clean-tools
.DELETE_ON_ERROR:

help:
	@echo "make server       run the server on http://localhost:8000/"
	@echo "make app          build and open the Mac app"
	@echo "make saver        build and install the screensaver"
	@echo "make android      build $(APK)"
	@echo "make phone        the same, then install it on a phone connected by USB"
	@echo "make all          build all of them, without running or installing any"
	@echo
	@echo "make tools        download the compilers now, rather than when needed (about 6 GB)"
	@echo "make clean        delete what was built"
	@echo "make clean-tools  delete the downloaded Android compilers"

all: ghc $(WASM)/.installed $(SDK)/.installed
	stack build
	mac/build.sh
	WASM="$(WASM)" ANDROID_HOME="$(SDK)" android/build.sh

server: ghc
	stack build sdf:exe:sdf
	stack exec sdf

app: ghc
	mac/build.sh
	open mac/build/sdf.app

saver: ghc
	mac/build.sh install

android: $(WASM)/.installed $(SDK)/.installed
	WASM="$(WASM)" ANDROID_HOME="$(SDK)" android/build.sh

phone: android
	"$(SDK)/platform-tools/adb" install -r $(APK)

tools: ghc wasm sdk
wasm: $(WASM)/.installed
sdk: $(SDK)/.installed

# The normal compiler, shared with your other projects
ghc:
	@command -v ghcup >/dev/null || { echo "Install ghcup first: https://www.haskell.org/ghcup/"; exit 1; }
	@command -v stack >/dev/null || ghcup install stack
	@ghcup whereis ghc $(GHC_VERSION) >/dev/null 2>&1 || ghcup install ghc $(GHC_VERSION)

# GHC for WebAssembly. Its installer wants jq and zstd; these stand in for them, so
# that neither Homebrew nor Rosetta is needed.
$(WASM)/.installed:
	@echo "== Downloading GHC for WebAssembly (about 6 GB once installed)"
	rm -rf "$(WASM)" "$(TOOLS)/ghc-wasm-setup" "$(TOOLS)/bin"
	mkdir -p "$(TOOLS)/ghc-wasm-setup" "$(TOOLS)/bin"
	curl -fsSL "$(JQ_URL)" -o "$(TOOLS)/bin/jq"
	echo "$(JQ_SHA256)  $(TOOLS)/bin/jq" | shasum -a 256 -c -
	printf '%s\n' '#!/bin/sh' '# unzstd <file> -o <output>' \
	  'exec "$(WASM)/nodejs/bin/node" -e "const fs = require(\"fs\"); fs.writeFileSync(process.argv[2], require(\"zlib\").zstdDecompressSync(fs.readFileSync(process.argv[1])))" "$$1" "$$3"' \
	  > "$(TOOLS)/bin/unzstd"
	chmod +x "$(TOOLS)/bin/jq" "$(TOOLS)/bin/unzstd"
	curl -fsSL "https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta/-/archive/$(WASM_COMMIT)/ghc-wasm-meta.tar.gz" \
	  | tar xz --strip-components=1 -C "$(TOOLS)/ghc-wasm-setup"
	PATH="$(TOOLS)/bin:$$PATH" PREFIX="$(WASM)" FLAVOUR=9.10 "$(TOOLS)/ghc-wasm-setup/setup.sh"
	rm -rf "$(TOOLS)/ghc-wasm-setup" "$(TOOLS)/bin"
	touch $@

$(SDK)/.installed:
	@echo "== Downloading the Android SDK (about 0.5 GB), accepting its licences for you:"
	@echo "   https://developer.android.com/studio/terms"
	@javac -version >/dev/null 2>&1 || { echo "Install a JDK first, 17 or later"; exit 1; }
	rm -rf "$(SDK)" "$(TOOLS)/sdk.zip"
	mkdir -p "$(SDK)"
	curl -fsSL "$(SDK_URL)" -o "$(TOOLS)/sdk.zip"
	unzip -q "$(TOOLS)/sdk.zip" -d "$(SDK)"
	rm "$(TOOLS)/sdk.zip"
	yes | "$(SDK)/cmdline-tools/bin/sdkmanager" --sdk_root="$(SDK)" --licenses >/dev/null
	"$(SDK)/cmdline-tools/bin/sdkmanager" --sdk_root="$(SDK)" "platforms;android-35" "build-tools;35.0.0" "platform-tools"
	touch $@

clean:
	rm -rf .stack-work dist-newstyle mac/build android/build

clean-tools:
	rm -rf "$(TOOLS)"
