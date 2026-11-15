.PHONY: all emacs-dyn macos run macos-app dist test clean xcframework

all:
	zig build -Doptimize=ReleaseSafe
	cp zig-out/lib/*omg-dyn.* emacs/omg-dyn.so
ifeq ($(shell uname -s),Darwin)
	$(MAKE) xcframework
endif

emacs-dyn:
	zig build -Doptimize=ReleaseFast
	cp zig-out/lib/*omg-dyn.* emacs/omg-dyn.so

XCFRAMEWORK := zig-out/OMGBridge.xcframework
ZIG_BRIDGE_LIB := zig-out/lib/libomgbridge.a
BRIDGE_HEADERS := macos/COMGBridge/include

# Bundle Zig static library and C-ABI headers into an Apple-standard XCFramework.
# This allows SwiftPM to consume the Zig core via a first-class `.binaryTarget`,
# eliminating the need for `.unsafeFlags` or manual timestamp-touching hacks.
xcframework: $(XCFRAMEWORK)

# Rebuild the XCFramework only when the underlying Zig static library or headers change.
$(XCFRAMEWORK): $(ZIG_BRIDGE_LIB) $(BRIDGE_HEADERS)/omg_bridge.h $(BRIDGE_HEADERS)/module.modulemap
	@rm -rf $(XCFRAMEWORK)
	xcodebuild -create-xcframework \
		-library $(ZIG_BRIDGE_LIB) \
		-headers $(BRIDGE_HEADERS) \
		-output $(XCFRAMEWORK)

macos: all
	cd macos && swift build

run: all
	cd macos && swift run

dist:
	bash scripts/package.sh

macos-app: dist

test: all
	$(MAKE) -C emacs lisp-test

clean:
	rm -f emacs/omg-dyn.so
	rm -rf .zig-cache zig-out dist macos/.build
