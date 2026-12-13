#!/bin/bash
# Notarize a signed Fresh.app, .dmg or .pkg with Apple's notary service and
# staple the ticket to it, so Gatekeeper accepts it on first launch, offline
# included.
#
# Usage:
#   ./notarize.sh <file-to-submit> [<file-to-staple>]
#
# A .dmg or .pkg is submitted and stapled as is. An .app cannot be submitted
# directly: zip it (`ditto -c -k --keepParent Fresh.app Fresh.zip`), submit the
# zip, and name the .app as the file to staple.
#
# Authenticates with an App Store Connect API key:
#   APPLE_API_KEY_PATH   path to the AuthKey_XXXXXXXXXX.p8 file
#   APPLE_API_KEY_ID     its key id
#   APPLE_API_ISSUER_ID  the issuer id shown with it in App Store Connect

set -euo pipefail

submit="${1:?usage: notarize.sh <file-to-submit> [<file-to-staple>]}"
staple="${2:-$1}"
: "${APPLE_API_KEY_PATH:?set APPLE_API_KEY_PATH}"
: "${APPLE_API_KEY_ID:?set APPLE_API_KEY_ID}"
: "${APPLE_API_ISSUER_ID:?set APPLE_API_ISSUER_ID}"

auth=(--key "$APPLE_API_KEY_PATH" --key-id "$APPLE_API_KEY_ID" --issuer "$APPLE_API_ISSUER_ID")

echo "Submitting $(basename "$submit") for notarization"
# `submit --wait` can exit 0 for a submission Apple rejected, so the verdict
# comes from the JSON status, not the exit code.
out=$(xcrun notarytool submit "$submit" "${auth[@]}" --wait --timeout 45m --output-format json) || true
echo "$out"
id=$(jq -r '.id // empty' <<<"$out" 2>/dev/null || true)
status=$(jq -r '.status // empty' <<<"$out" 2>/dev/null || true)

if [ "$status" != "Accepted" ]; then
    echo "::error::notarization of $(basename "$submit") ended as '${status:-no status}'"
    if [ -n "$id" ]; then
        xcrun notarytool log "$id" "${auth[@]}" || true
    fi
    exit 1
fi

xcrun stapler staple "$staple"
xcrun stapler validate "$staple"
