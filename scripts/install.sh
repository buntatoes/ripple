#!/usr/bin/env sh
# SPDX-License-Identifier: MIT-CMU
# Copyright (c) 2026 buntatoes
#
# Build and install ripple into PREFIX/bin (default: $HOME/.local/bin), and
# register Applications and Desktop launchers for the current user.
#
# Remote usage:
#   curl -fsSL https://raw.githubusercontent.com/buntatoes/ripple/main/scripts/install.sh | sh
# Local checkout usage:
#   ./scripts/install.sh --local [--prefix DIR] [--bindir DIR] [--ref REF] [--skip-test] [--no-desktop]

set -eu

REPO_URL="${RIPPLE_REPO:-https://github.com/buntatoes/ripple.git}"
REF="${RIPPLE_REF:-main}"
TARBALL_URL="${RIPPLE_TARBALL:-}"
TARBALL_CUSTOM=0
if [ -n "$TARBALL_URL" ]; then
  TARBALL_CUSTOM=1
fi
PREFIX="${PREFIX:-$HOME/.local}"
BINDIR="${BINDIR:-}"
LOCAL_MODE=0
SKIP_TEST=0
NO_DESKTOP=0

require_arg() {
  if [ "$2" -lt 2 ]; then
    echo "ripple install: '$1' requires an argument" >&2
    exit 1
  fi
}

while [ $# -gt 0 ]; do
  case "$1" in
    --prefix)
      require_arg "$1" "$#"
      shift
      PREFIX="$1"
      ;;
    --prefix=*)
      PREFIX="${1#--prefix=}"
      ;;
    --bindir)
      require_arg "$1" "$#"
      shift
      BINDIR="$1"
      ;;
    --bindir=*)
      BINDIR="${1#--bindir=}"
      ;;
    --ref)
      require_arg "$1" "$#"
      shift
      REF="$1"
      TARBALL_CUSTOM=0
      ;;
    --ref=*)
      REF="${1#--ref=}"
      TARBALL_CUSTOM=0
      ;;
    --local)
      LOCAL_MODE=1
      ;;
    --skip-test)
      SKIP_TEST=1
      ;;
    --no-desktop)
      NO_DESKTOP=1
      ;;
    -h|--help)
      echo "Usage: install.sh [--local] [--prefix DIR] [--bindir DIR] [--ref REF] [--skip-test] [--no-desktop]"
      echo "Builds and installs ripple (requires GHC and make/gmake) and adds Applications/Desktop launchers."
      exit 0
      ;;
    *)
      echo "ripple install: unknown option '$1'" >&2
      exit 1
      ;;
  esac
  shift
done

if [ -z "$BINDIR" ]; then
  if [ -z "$PREFIX" ]; then
    echo "ripple install: --prefix must not be empty" >&2
    exit 1
  fi
  BINDIR="${PREFIX%/}/bin"
else
  case "$BINDIR" in
    /) ;;
    */) BINDIR="${BINDIR%/}" ;;
  esac
fi

UNAME_S="$(uname -s | tr '[:upper:]' '[:lower:]')"
case "$UNAME_S" in
  linux) OS="linux" ;;
  freebsd|openbsd|netbsd|dragonfly) OS="bsd" ;;
  darwin) OS="darwin" ;;
  *)
    echo "ripple install: unsupported OS '$UNAME_S'" >&2
    exit 1
    ;;
esac

if ! command -v ghc >/dev/null 2>&1; then
  echo "ripple install: 'ghc' not found in PATH." >&2
  echo "Install GHC (for example via ghcup or your OS package manager) and re-run." >&2
  exit 1
fi

MAKE_CMD=""
if [ "$OS" = "bsd" ] && command -v gmake >/dev/null 2>&1; then
  MAKE_CMD="gmake"
elif command -v make >/dev/null 2>&1; then
  MAKE_CMD="make"
elif command -v gmake >/dev/null 2>&1; then
  MAKE_CMD="gmake"
else
  echo "ripple install: 'make' (or 'gmake') not found in PATH." >&2
  exit 1
fi

fetch_to_file() {
  url="$1"
  out="$2"
  if command -v curl >/dev/null 2>&1; then
    curl -fsSL "$url" -o "$out"
  elif command -v fetch >/dev/null 2>&1; then
    fetch -qo "$out" "$url"
  elif command -v wget >/dev/null 2>&1; then
    wget -qO "$out" "$url"
  else
    echo "ripple install: curl, fetch, or wget is required." >&2
    return 1
  fi
}

sh_quote() {
  printf "'"
  printf '%s' "$1" | sed "s/'/'\\\\''/g"
  printf "'"
}

desktop_escape_exec() {
  val="$1"
  case "$val" in
    *[[:space:]\"\'\\\$\`\&\;\(\)\|\<\>\~\*\?\#]*)
      esc="$(printf '%s' "$val" | sed -e 's/\\/\\\\/g' -e 's/"/\\"/g' -e 's/`/\\`/g' -e 's/\$/\\$/g' -e 's/%/%%/g')"
      printf '"%s"' "$esc"
      ;;
    *)
      printf '%s' "$val" | sed -e 's/%/%%/g'
      ;;
  esac
}

desktop_escape_tryexec() {
  val="$1"
  case "$val" in
    *[[:space:]\"\'\\\$\`\&\;\(\)\|\<\>\~\*\?\#]*)
      esc="$(printf '%s' "$val" | sed -e 's/\\/\\\\/g' -e 's/"/\\"/g' -e 's/`/\\`/g' -e 's/\$/\\$/g')"
      printf '"%s"' "$esc"
      ;;
    *)
      printf '%s' "$val"
      ;;
  esac
}

xml_escape() {
  printf '%s' "$1" | sed -e 's/&/\&amp;/g' -e 's/</\&lt;/g' -e 's/>/\&gt;/g'
}

atomic_install_file() {
  src="$1"
  dst="$2"
  mode="$3"
  tmp="${dst}.tmp.$$"
  rm -f "$tmp"
  cp "$src" "$tmp"
  chmod "$mode" "$tmp"
  mv -f "$tmp" "$dst"
}

TMP_DIR=""
cleanup() {
  if [ -n "$TMP_DIR" ] && [ -d "$TMP_DIR" ]; then
    rm -rf "$TMP_DIR"
  fi
}
trap cleanup EXIT
trap 'cleanup; exit 130' INT
trap 'cleanup; exit 143' TERM

if [ "$LOCAL_MODE" -eq 1 ]; then
  if [ -z "${0:-}" ] || [ ! -f "$0" ]; then
    echo "ripple install: --local requires running scripts/install.sh from a checkout." >&2
    exit 1
  fi
  SCRIPT_DIR="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
  SRC_DIR="$(CDPATH= cd -- "$SCRIPT_DIR/.." && pwd)"
else
  TMP_DIR="$(mktemp -d)"
  if [ "$TARBALL_CUSTOM" -eq 0 ] && command -v git >/dev/null 2>&1 && git clone --depth 1 --branch "$REF" "$REPO_URL" "$TMP_DIR/ripple" >/dev/null 2>&1; then
    SRC_DIR="$TMP_DIR/ripple"
  else
    if [ "$TARBALL_CUSTOM" -eq 0 ]; then
      TARBALL_URL="https://github.com/buntatoes/ripple/archive/${REF}.tar.gz"
    fi
    ARCHIVE_FILE="$TMP_DIR/ripple.tar.gz"
    echo "Downloading ripple source archive ($REF)..."
    fetch_to_file "$TARBALL_URL" "$ARCHIVE_FILE"
    tar -xzf "$ARCHIVE_FILE" -C "$TMP_DIR"
    SRC_DIR=""
    for d in "$TMP_DIR"/*; do
      if [ -d "$d" ] && [ -f "$d/Makefile" ] && [ -f "$d/src/Main.hs" ]; then
        SRC_DIR="$d"
        break
      fi
    done
    if [ -z "$SRC_DIR" ]; then
      echo "ripple install: failed to locate extracted source directory." >&2
      exit 1
    fi
  fi
fi

echo "Building ripple..."
(cd "$SRC_DIR" && "$MAKE_CMD" build)

if [ "$SKIP_TEST" -eq 0 ]; then
  echo "Running self-test..."
  (cd "$SRC_DIR" && ./bin/ripple self-test)
fi

APP_VERSION="$("$SRC_DIR/bin/ripple" --version | awk 'NR==1{print $2}')"
if [ -z "$APP_VERSION" ]; then
  APP_VERSION="1.0.0"
fi

mkdir -p "$BINDIR"
atomic_install_file "$SRC_DIR/bin/ripple" "$BINDIR/ripple" 0755

RIPPLE_BIN_Q="$(sh_quote "$BINDIR/ripple")"
LAUNCH_TMP="$BINDIR/ripple-launch.tmp.$$"
cat > "$LAUNCH_TMP" <<EOF
#!/bin/sh
${RIPPLE_BIN_Q} --help
printf '\nRun "ripple status --root <dir>" or "ripple doctor --root <dir>" in a terminal.\n'
printf 'Press Enter to close... '
read -r _ || true
EOF
chmod 0755 "$LAUNCH_TMP"
mv -f "$LAUNCH_TMP" "$BINDIR/ripple-launch"

echo "Installed ripple ($APP_VERSION) to $BINDIR/ripple"

if [ "$NO_DESKTOP" -eq 0 ]; then
  if [ "$OS" = "darwin" ]; then
    APPS_DIR="$HOME/Applications"
    DESKTOP_DIR="$HOME/Desktop"
    APP_BUNDLE="$APPS_DIR/ripple.app"
    mkdir -p "$APP_BUNDLE/Contents/MacOS" "$APP_BUNDLE/Contents/Resources" "$DESKTOP_DIR"

    APP_VER_XML="$(xml_escape "$APP_VERSION")"
    cat > "$APP_BUNDLE/Contents/Info.plist" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>CFBundleName</key>
  <string>ripple</string>
  <key>CFBundleDisplayName</key>
  <string>ripple</string>
  <key>CFBundleIdentifier</key>
  <string>io.github.buntatoes.ripple</string>
  <key>CFBundleVersion</key>
  <string>${APP_VER_XML}</string>
  <key>CFBundleShortVersionString</key>
  <string>${APP_VER_XML}</string>
  <key>CFBundleExecutable</key>
  <string>ripple</string>
  <key>CFBundlePackageType</key>
  <string>APPL</string>
  <key>LSApplicationCategoryType</key>
  <string>public.app-category.developer-tools</string>
  <key>NSHighResolutionCapable</key>
  <true/>
</dict>
</plist>
EOF

    LAUNCH_CMD="$DESKTOP_DIR/ripple.command"
    LAUNCH_CMD_Q="$(sh_quote "$LAUNCH_CMD")"
    LAUNCH_BIN_Q="$(sh_quote "$BINDIR/ripple-launch")"

    cat > "$LAUNCH_CMD" <<EOF
#!/bin/sh
exec ${LAUNCH_BIN_Q}
EOF
    chmod 0755 "$LAUNCH_CMD"

    cat > "$APP_BUNDLE/Contents/MacOS/ripple" <<EOF
#!/bin/sh
if [ \$# -gt 0 ] || [ -t 0 ]; then
  exec ${RIPPLE_BIN_Q} "\$@"
fi
exec /usr/bin/open -a Terminal ${LAUNCH_CMD_Q}
EOF
    chmod 0755 "$APP_BUNDLE/Contents/MacOS/ripple"

    if [ -f "$SRC_DIR/assets/ripple.svg" ]; then
      cp -f "$SRC_DIR/assets/ripple.svg" "$APP_BUNDLE/Contents/Resources/ripple.svg"
    fi

    echo "App bundle installed at $APP_BUNDLE"
    echo "Desktop launcher installed at $LAUNCH_CMD"
  else
    USER_DATA_DIR="${XDG_DATA_HOME:-$HOME/.local/share}"
    USER_APPS_DIR="$USER_DATA_DIR/applications"
    USER_ICON_ROOT="$USER_DATA_DIR/icons/hicolor"
    USER_ICONS_DIR="$USER_ICON_ROOT/scalable/apps"
    DESKTOP_DIR=""
    if [ -n "${XDG_DESKTOP_DIR:-}" ]; then
      DESKTOP_DIR="$XDG_DESKTOP_DIR"
    elif command -v xdg-user-dir >/dev/null 2>&1; then
      DESKTOP_DIR="$(xdg-user-dir DESKTOP 2>/dev/null || true)"
    fi
    if [ -z "$DESKTOP_DIR" ] || [ "$DESKTOP_DIR" = "$HOME" ]; then
      DESKTOP_DIR="$HOME/Desktop"
    fi

    mkdir -p "$USER_APPS_DIR" "$USER_ICONS_DIR" "$DESKTOP_DIR"

    if [ -f "$SRC_DIR/assets/ripple.svg" ]; then
      atomic_install_file "$SRC_DIR/assets/ripple.svg" "$USER_ICONS_DIR/ripple.svg" 0644
    fi

    TRYEXEC_VAL="$(desktop_escape_tryexec "$BINDIR/ripple")"
    EXEC_VAL="$(desktop_escape_exec "$BINDIR/ripple-launch")"
    DESKTOP_CONTENT="[Desktop Entry]
Version=1.0
Type=Application
Name=ripple
GenericName=Workspace Test Runner
Comment=Multi-repository status matrix, dependency graph, doctor, and streaming test runner
TryExec=${TRYEXEC_VAL}
Exec=${EXEC_VAL}
Icon=ripple
Terminal=true
Categories=Development;
Keywords=ripple;git;workspace;test;dependency;graph;haskell;
"
    printf '%s' "$DESKTOP_CONTENT" > "$USER_APPS_DIR/ripple.desktop.tmp.$$"
    chmod 0644 "$USER_APPS_DIR/ripple.desktop.tmp.$$"
    mv -f "$USER_APPS_DIR/ripple.desktop.tmp.$$" "$USER_APPS_DIR/ripple.desktop"

    printf '%s' "$DESKTOP_CONTENT" > "$DESKTOP_DIR/ripple.desktop.tmp.$$"
    chmod 0755 "$DESKTOP_DIR/ripple.desktop.tmp.$$"
    mv -f "$DESKTOP_DIR/ripple.desktop.tmp.$$" "$DESKTOP_DIR/ripple.desktop"

    if command -v update-desktop-database >/dev/null 2>&1; then
      update-desktop-database "$USER_APPS_DIR" >/dev/null 2>&1 || true
    fi
    if [ -f "$USER_ICON_ROOT/index.theme" ] && command -v gtk-update-icon-cache >/dev/null 2>&1; then
      gtk-update-icon-cache -f -t "$USER_ICON_ROOT" >/dev/null 2>&1 || true
    fi

    echo "Applications launcher installed at $USER_APPS_DIR/ripple.desktop"
    echo "Desktop launcher installed at $DESKTOP_DIR/ripple.desktop"
  fi
fi

case ":${PATH:-}:" in
  *:"$BINDIR":*) ;;
  *)
    echo "Note: $BINDIR is not currently in your PATH."
    echo "Add it with: export PATH=\"$BINDIR:\$PATH\""
    ;;
esac
