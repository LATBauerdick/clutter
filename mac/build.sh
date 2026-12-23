#!/bin/bash
# Build "Open in clutter.app" into ~/Applications (macOS). The app gets an id of its own and an
# ad hoc signature.
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
APP="$HOME/Applications/Open in clutter.app"
ID="local.clutter.open-in-clutter"

mkdir -p "$HOME/Applications"
if [ -e "$APP" ]; then
    /usr/bin/trash "$APP"
fi
osacompile -l JavaScript -o "$APP" "$HERE/open-in-clutter.js"
plutil -replace CFBundleIdentifier -string "$ID" "$APP/Contents/Info.plist"
# the icon (icon.svg, packed as icon.icns); a newer osacompile may name its own icon in an
# asset catalog, which would win over the file
cp "$HERE/icon.icns" "$APP/Contents/Resources/clutter.icns"
plutil -replace CFBundleIconFile -string clutter "$APP/Contents/Info.plist"
plutil -remove CFBundleIconName "$APP/Contents/Info.plist" 2>/dev/null || true
xattr -cr "$APP" || true
# an applet may write its state back into its script, which would break the signature
chmod a-w "$APP/Contents/Resources/Scripts/main.scpt"
codesign --force --sign - --identifier "$ID" "$APP"
codesign --verify --strict "$APP"
# the Dock and Finder keep the old icon until they are told
touch "$APP"
/System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister -f "$APP" || true
killall Dock || true
echo "built: $APP"
