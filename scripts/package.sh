#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"

echo "==> 1. Building Zig core static library (ReleaseFast)..."
cd "${ROOT_DIR}"
zig build -Doptimize=ReleaseFast "$@"

# Assemble OMGBridge.xcframework for SwiftPM binaryTarget consumption in release mode
rm -rf "${ROOT_DIR}/zig-out/OMGBridge.xcframework"
xcodebuild -create-xcframework \
  -library "${ROOT_DIR}/zig-out/lib/libomgbridge.a" \
  -headers "${ROOT_DIR}/macos/COMGBridge/include" \
  -output "${ROOT_DIR}/zig-out/OMGBridge.xcframework"

echo "==> 2. Building Swift application (release)..."
cd "${ROOT_DIR}/macos"
swift build -c release

echo "==> 3. Assembling OhMyGithub.app bundle..."
DIST_DIR="${ROOT_DIR}/dist"
APP_DIR="${DIST_DIR}/OhMyGithub.app"
CONTENTS_DIR="${APP_DIR}/Contents"
MACOS_DIR="${CONTENTS_DIR}/MacOS"
RESOURCES_DIR="${CONTENTS_DIR}/Resources"

rm -rf "${APP_DIR}"
mkdir -p "${MACOS_DIR}" "${RESOURCES_DIR}"

cp "${ROOT_DIR}/macos/.build/release/OhMyGithub" "${MACOS_DIR}/OhMyGithub"
chmod +x "${MACOS_DIR}/OhMyGithub"

if [ ! -f "${ROOT_DIR}/resources/AppIcon.icns" ]; then
    echo "==> Generating AppIcon.icns..."
    swift "${ROOT_DIR}/scripts/generate_icon.swift"
fi
cp "${ROOT_DIR}/resources/AppIcon.icns" "${RESOURCES_DIR}/AppIcon.icns"
cp "${ROOT_DIR}/macos/Info.plist" "${CONTENTS_DIR}/Info.plist"

echo "==> 4. Signing app with Ad-hoc signature..."
xattr -cr "${APP_DIR}"
codesign --force --deep -s - "${APP_DIR}"

echo "==> 5. Creating DMG distribution archive..."
STAGING_DIR="${DIST_DIR}/dmg_staging"
rm -rf "${STAGING_DIR}" "${DIST_DIR}/OhMyGithub.dmg"
mkdir -p "${STAGING_DIR}"

cp -R "${APP_DIR}" "${STAGING_DIR}/"
ln -s /Applications "${STAGING_DIR}/Applications"

hdiutil create -volname "OhMyGithub" -srcfolder "${STAGING_DIR}" -ov -format UDZO "${DIST_DIR}/OhMyGithub.dmg"
rm -rf "${STAGING_DIR}"

echo "==> Done! Distribution artifacts created:"
echo "    App: ${APP_DIR}"
echo "    DMG: ${DIST_DIR}/OhMyGithub.dmg"
