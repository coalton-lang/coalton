#!/usr/bin/env bash

set -euo pipefail

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
PROJECT_ROOT=$(cd -- "$SCRIPT_DIR/.." && pwd)
APP_ROOT="$PROJECT_ROOT/mine-app"
README_SOURCE=${MINE_README_SOURCE:-"$PROJECT_ROOT/README.md"}
IOSEVKA_VERSION=34.3.0

: "${MINE_SIDECAR_SOURCE:?MINE_SIDECAR_SOURCE must be set}"
: "${MINE_SIDECAR_NAME:?MINE_SIDECAR_NAME must be set}"
: "${MINE_APP_BUNDLES:?MINE_APP_BUNDLES must be set}"

resolve_path() {
  case "$1" in
    /*) printf '%s\n' "$1" ;;
    *) printf '%s/%s\n' "$PWD" "$1" ;;
  esac
}

README_SOURCE=$(resolve_path "$README_SOURCE")
MINE_SIDECAR_SOURCE=$(resolve_path "$MINE_SIDECAR_SOURCE")

TMPDIR_ROOT=$(mktemp -d)
trap 'rm -rf "$TMPDIR_ROOT"' EXIT

extract_zip_files() {
  node - "$@" <<'JS'
const fs = require("fs");
const path = require("path");
const zlib = require("zlib");

const [zipPath, destDir, ...wanted] = process.argv.slice(2);
const remaining = new Set(wanted);
const fd = fs.openSync(zipPath, "r");

try {
  const readExact = (length, position) => {
    const buf = Buffer.allocUnsafe(length);
    let offset = 0;
    while (offset < length) {
      const n = fs.readSync(fd, buf, offset, length - offset, position + offset);
      if (n <= 0) {
        throw new Error(`Unexpected EOF reading ${zipPath}`);
      }
      offset += n;
    }
    return buf;
  };

  const fileSize = fs.fstatSync(fd).size;
  const tailLen = Math.min(fileSize, 65557);
  const tail = readExact(tailLen, fileSize - tailLen);

  let eocdOffset = -1;
  for (let i = tailLen - 22; i >= 0; i--) {
    if (tail.readUInt32LE(i) === 0x06054b50 && tail.readUInt16LE(i + 20) === tailLen - i - 22) {
      eocdOffset = i;
      break;
    }
  }
  if (eocdOffset < 0) {
    throw new Error(`Invalid zip archive (missing EOCD): ${zipPath}`);
  }

  const cdSize = tail.readUInt32LE(eocdOffset + 12);
  const cdOffset = tail.readUInt32LE(eocdOffset + 16);
  const cd = readExact(cdSize, cdOffset);

  for (let pos = 0; pos < cdSize && remaining.size > 0; ) {
    if (cd.readUInt32LE(pos) !== 0x02014b50) {
      throw new Error(`Invalid central directory header at offset ${pos}`);
    }
    const method = cd.readUInt16LE(pos + 10);
    const compSize = cd.readUInt32LE(pos + 20);
    const uncompSize = cd.readUInt32LE(pos + 24);
    const nameLen = cd.readUInt16LE(pos + 28);
    const extraLen = cd.readUInt16LE(pos + 30);
    const commentLen = cd.readUInt16LE(pos + 32);
    const localOffset = cd.readUInt32LE(pos + 42);
    const name = cd.toString("utf8", pos + 46, pos + 46 + nameLen);
    pos += 46 + nameLen + extraLen + commentLen;

    if (!remaining.has(name)) {
      continue;
    }

    const lfh = readExact(30, localOffset);
    if (lfh.readUInt32LE(0) !== 0x04034b50) {
      throw new Error(`Invalid local file header for ${name}`);
    }
    const dataOffset = localOffset + 30 + lfh.readUInt16LE(26) + lfh.readUInt16LE(28);
    const raw = readExact(compSize, dataOffset);

    let data;
    if (method === 0) {
      data = raw;
    } else if (method === 8) {
      data = zlib.inflateRawSync(raw);
    } else {
      throw new Error(`Unsupported zip compression method ${method} for ${name}`);
    }
    if (data.length !== uncompSize) {
      throw new Error(`Size mismatch extracting ${name}: got ${data.length}, expected ${uncompSize}`);
    }

    fs.writeFileSync(path.join(destDir, path.basename(name)), data);
    remaining.delete(name);
  }

  if (remaining.size > 0) {
    throw new Error(`Missing zip entries: ${Array.from(remaining).join(", ")}`);
  }
} finally {
  fs.closeSync(fd);
}
JS
}

mkdir -p "$APP_ROOT/dist/fonts"
curl -L -o "$TMPDIR_ROOT/iosevka.zip" \
  "https://github.com/be5invis/Iosevka/releases/download/v${IOSEVKA_VERSION}/PkgWebFont-IosevkaFixedSlab-${IOSEVKA_VERSION}.zip"
extract_zip_files "$TMPDIR_ROOT/iosevka.zip" "$APP_ROOT/dist/fonts" \
  "WOFF2/IosevkaFixedSlab-Extended.woff2" \
  "WOFF2/IosevkaFixedSlab-ExtendedBold.woff2" \
  "WOFF2/IosevkaFixedSlab-ExtendedItalic.woff2" \
  "WOFF2/IosevkaFixedSlab-ExtendedBoldItalic.woff2"

mkdir -p "$APP_ROOT/src-tauri/binaries"
cp "$MINE_SIDECAR_SOURCE" "$APP_ROOT/src-tauri/binaries/$MINE_SIDECAR_NAME"
chmod +x "$APP_ROOT/src-tauri/binaries/$MINE_SIDECAR_NAME" || true
case "$MINE_SIDECAR_NAME" in
  *.exe) raylib=raylib-6.2.dll ;;
  *) raylib=libraylib.6.2.0.dylib ;;
esac
cp "$(dirname "$MINE_SIDECAR_SOURCE")/$raylib" "$APP_ROOT/src-tauri/binaries/$raylib"

cd "$APP_ROOT"
npm install

# Build TAURI_CONFIG JSON from optional env vars:
#   MINE_VERSION      → sets top-level "version"
#   MINE_SIGN_COMMAND → sets bundle.windows.signCommand (Tauri calls
#                       this for every signable binary + the installer)
CONFIG_JSON="{}"
if [ -n "${MINE_VERSION:-}" ]; then
  CONFIG_JSON=$(echo "$CONFIG_JSON" | jq --arg v "$MINE_VERSION" '.version = $v')
fi
if [ -n "${MINE_SIGN_COMMAND:-}" ]; then
  CONFIG_JSON=$(echo "$CONFIG_JSON" | jq --arg s "$MINE_SIGN_COMMAND" '.bundle.windows.signCommand = $s')
fi

if [ "$CONFIG_JSON" != "{}" ]; then
  CONFIG_FILE="$TMPDIR_ROOT/tauri-config-override.json"
  echo "$CONFIG_JSON" > "$CONFIG_FILE"
  echo "Tauri config override: $(cat "$CONFIG_FILE")"
  npx tauri build --bundles "$MINE_APP_BUNDLES" --config "$CONFIG_FILE"
else
  npx tauri build --bundles "$MINE_APP_BUNDLES"
fi

if [[ "${MINE_CREATE_DMG:-0}" == "1" ]]; then
  mkdir -p "$TMPDIR_ROOT/mine-dmg"
  cp -R "$APP_ROOT/src-tauri/target/release/bundle/macos/mine.app" "$TMPDIR_ROOT/mine-dmg/"
  cp "$README_SOURCE" "$TMPDIR_ROOT/mine-dmg/"
  hdiutil create -volname "mine" \
    -srcfolder "$TMPDIR_ROOT/mine-dmg" \
    -ov -format UDZO \
    "$APP_ROOT/src-tauri/target/release/bundle/macos/mine.dmg"
fi
