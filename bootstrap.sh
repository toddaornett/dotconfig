#!/usr/bin/env bash
set -euo pipefail

ZSHENV="$HOME/.zshenv"
ZSHRC="$HOME/.config/todd/zsh/zshrc"
ZSH_BOOTSTRAP="$HOME/.config/todd/zsh/bootstrap.zsh"
HOME_ZSHRC="$HOME/.zshrc"
ZDOTDIR_DIR="$HOME/.config/zsh"
BUILD_FLAGS_MARKER="Homebrew/macOS build flags (bootstrap)"
MIGRATED_ZSHRC_MARKER="home .zshrc migration (bootstrap)"
MISE_MARKER="mise version manager (bootstrap)"
MISE_ZSHENV_MARKER="mise PATH/shims (bootstrap)"
EMACS_WRAPPERS_ZSHENV_MARKER="Emacs wrappers on PATH (bootstrap)"
PATH_DEDUPE_ZSHENV_MARKER="PATH/FPATH de-duplication (bootstrap)"
PATH_DEDUPE_ZSHENV_LINE='[[ -n ${ZSH_VERSION:-} ]] && typeset -U path PATH fpath FPATH'
EMACS_PACKAGE="emacs-plus@32"
# Floor, not a pin: adopt/upgrade may move $EMACS_PACKAGE to a newer emacs-plus@N.
EMACS_MAJOR_FLOOR=32
EDITOR_CONFIG="$HOME/.editorconfig"

check_and_install_xcode() {
  echo "🔍 Checking Xcode Command Line Tools status..."
  if xcode-select -p >/dev/null 2>&1; then
    if pkgutil --pkg-info com.apple.pkg.CLTools_Executables >/dev/null 2>&1; then
      echo "✅ Xcode Command Line Tools are already installed and linked properly."
      return 0
    else
      echo "⚠️  Path exists but package receipt is missing. Your CLT might be corrupted."
    fi
  else
    echo "❌ Xcode Command Line Tools are missing entirely."
  fi
  echo "🚀 Launching Xcode Command Line Tools installer..."
  xcode-select --install
}
check_and_install_xcode

# Where a Homebrew installation may live, in preference order. Used to find a
# brew that is installed but off PATH, and to verify a fresh installation.
HOMEBREW_PREFIX_CANDIDATES=(/opt/homebrew /usr/local)

note_shell_init_for_builds() {
  echo "   Update $ZSH_BOOTSTRAP with SDKROOT and Homebrew include/lib paths,"
  echo "   then restart your shell: source ~/.config/zsh/.zshrc"
}

# Load the user's shell environment into this bash process. bootstrap.sh runs
# under bash, which never reads ~/.zshenv, so without this the first `brew` call
# below fails on a clean login, cron job, or CI runner that has no Homebrew on
# PATH yet.
#
# Only ~/.zshenv is sourced: it is the authoritative env file (PATH, XDG homes,
# tool env). ~/.zprofile and ~/.zshrc are interactive zsh config (mise
# activation, compinit, fzf key bindings) and cannot be sourced by bash.
load_shell_env() {
  if [[ -f "$ZSHENV" ]]; then
    # ~/.zshenv is a zsh file. Read it quietly: zsh-only lines (e.g. `path+=`
    # entries; the `typeset -U` line is guarded by ZSH_VERSION) are harmless
    # here, and zsh itself reports any genuine error to the user.
    # shellcheck disable=SC1090,SC1091
    source "$ZSHENV" 2>/dev/null || true
  fi

  # Seed the standard Homebrew prefixes only when ~/.zshenv is absent or did not
  # put a working `brew` on PATH, so a fresh machine still resolves it.
  if ! command -v brew >/dev/null 2>&1; then
    local prefix
    for prefix in "${HOMEBREW_PREFIX_CANDIDATES[@]}"; do
      if [[ -x "$prefix/bin/brew" ]]; then
        PATH="$prefix/bin:$PATH"
        break
      fi
    done
  fi

  # Sourcing ~/.zshenv prepends unconditionally, and bash (unlike zsh's
  # `typeset -U path`) does not de-duplicate PATH. Collapse duplicates, keeping
  # the first occurrence, so repeated loads leave PATH stable.
  local deduped
  deduped="$(printf '%s' "$PATH" | tr ':' '\n' | awk '!seen[$0]++' | paste -sd: -)"
  PATH="$deduped"
  export PATH
}

# Homebrew must exist before BREW_PREFIX is resolved; a clean machine has no
# brew at all, so install it here instead of letting `brew --prefix` abort under
# `set -e`. An existing install that is merely off PATH is reused, not
# reinstalled (load_shell_env normally already fixed that case).
ensure_homebrew_installed() {
  if command -v brew >/dev/null 2>&1; then
    return 0
  fi

  local prefix
  for prefix in "${HOMEBREW_PREFIX_CANDIDATES[@]}"; do
    if [[ -x "$prefix/bin/brew" ]]; then
      PATH="$prefix/bin:$PATH"
      export PATH
      echo "🍺 Found Homebrew at $prefix (added to PATH)"
      return 0
    fi
  done

  if ! command -v curl >/dev/null 2>&1; then
    echo "❌ Homebrew is missing and curl is unavailable to install it."
    exit 1
  fi

  echo "🍺 Installing Homebrew (this takes a while)..."
  local installer
  if ! installer="$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"; then
    echo "❌ Could not download the Homebrew installer."
    exit 1
  fi
  if ! NONINTERACTIVE=1 /bin/bash -c "$installer"; then
    echo "❌ Homebrew installation failed."
    exit 1
  fi

  for prefix in "${HOMEBREW_PREFIX_CANDIDATES[@]}"; do
    if [[ -x "$prefix/bin/brew" ]]; then
      PATH="$prefix/bin:$PATH"
      export PATH
      echo "🍺 Homebrew installed at $prefix"
      return 0
    fi
  done

  echo "❌ Homebrew installed but no brew executable was found."
  exit 1
}

ensure_zdotdir_in_zshenv() {
  local line='export ZDOTDIR=~/.config/zsh'
  grep -Fqx "$line" "$ZSHENV" 2>/dev/null || echo "$line" >>"$ZSHENV"
}

# After ZDOTDIR is set, zsh reads $ZDOTDIR/.zsh{env,profile,rc,login} and ignores
# the same files in $HOME. Nested shells already have ZDOTDIR exported, so they
# skip ~/.zshenv unless $ZDOTDIR/.zshenv bridges back to it.
ensure_zdotdir_file_sources() {
  local dest="$1"
  local src="$2"
  local comment="$3"
  local src_home="${src/#$HOME/\$HOME}"

  [[ -f "$src" ]] || return 0
  mkdir -p "$(dirname "$dest")"

  if [[ -f "$dest" ]] && { grep -Fq "$src" "$dest" || grep -Fq "$src_home" "$dest"; }; then
    return 0
  fi

  local line="[[ -f \"$src_home\" ]] && source \"$src_home\""
  if [[ ! -f "$dest" ]]; then
    {
      echo "# $comment"
      echo "# Managed by ~/.config/bootstrap.sh — do not remove the source line."
      echo "$line"
    } >"$dest"
    echo "  Created $dest → $src"
  else
    {
      echo ""
      echo "# $comment"
      echo "$line"
    } >>"$dest"
    echo "  Added source of $src to $dest"
  fi
}

ensure_zdotdir_home_zshrc_bridge() {
  local zdot_rc="$ZDOTDIR_DIR/.zshrc"
  local marker='_TODD_SOURCING_HOME_ZSHRC'
  mkdir -p "$ZDOTDIR_DIR"
  [[ -f "$zdot_rc" ]] || return 0
  grep -Fq "$marker" "$zdot_rc" 2>/dev/null && return 0
  cat >>"$zdot_rc" <<'EOF'

# ~/.zshrc is skipped when ZDOTDIR is set. Load it for extra home-level aliases.
# The guard prevents recursion when ~/.zshrc sources this file.
if [[ -z ${_TODD_SOURCING_HOME_ZSHRC:-} && -o interactive && -f "$HOME/.zshrc" ]]; then
  _TODD_SOURCING_HOME_ZSHRC=1
  source "$HOME/.zshrc"
  unset _TODD_SOURCING_HOME_ZSHRC
fi
EOF
  echo "  Added ~/.zshrc bridge to $zdot_rc"
}

ensure_home_zshrc_sources_zdotdir() {
  local marker='_TODD_SOURCING_HOME_ZSHRC'
  touch "$HOME_ZSHRC"
  grep -Fq "$marker" "$HOME_ZSHRC" 2>/dev/null && return 0
  local tmp
  tmp="$(mktemp)"
  cat >"$tmp" <<'EOF'
# Shell config lives under ~/.config/todd/zsh/ (ZDOTDIR=~/.config/zsh in ~/.zshenv).
# Interactive startup file: ~/.config/zsh/.zshrc (sources ~/.config/todd/zsh/zshrc).
# Bootstrap-managed settings: ~/.config/todd/zsh/bootstrap.zsh
#
# New shells with ZDOTDIR set read ~/.config/zsh/.zshrc, not this file.
# Source that file so `source ~/.zshrc` and ZDOTDIR-unset shells still load
# aliases*.zsh. The guard in ~/.config/zsh/.zshrc prevents recursion.
if [[ -z ${_TODD_SOURCING_HOME_ZSHRC:-} && -f "${ZDOTDIR:-$HOME/.config/zsh}/.zshrc" ]]; then
  source "${ZDOTDIR:-$HOME/.config/zsh}/.zshrc"
fi
EOF
  cat "$HOME_ZSHRC" >>"$tmp"
  mv "$tmp" "$HOME_ZSHRC"
  echo "  Added ZDOTDIR .zshrc source to $HOME_ZSHRC"
}

ensure_zdotdir_startup_files() {
  echo "🐚 Ensuring ZDOTDIR ($ZDOTDIR_DIR) sources your real zsh config..."
  mkdir -p "$ZDOTDIR_DIR"
  ensure_zdotdir_file_sources \
    "$ZDOTDIR_DIR/.zshrc" \
    "$ZSHRC" \
    "ZDOTDIR entry point. Real interactive config: ~/.config/todd/zsh/zshrc"
  ensure_zdotdir_home_zshrc_bridge
  ensure_home_zshrc_sources_zdotdir
  ensure_zdotdir_file_sources \
    "$ZDOTDIR_DIR/.zprofile" \
    "$HOME/.zprofile" \
    "ZDOTDIR login profile. Bridges to ~/.zprofile (Homebrew/mise PATH)"
  ensure_zdotdir_file_sources \
    "$ZDOTDIR_DIR/.zshenv" \
    "$ZSHENV" \
    "ZDOTDIR env. Nested zsh already has ZDOTDIR set, so ~/.zshenv would be skipped"
  ensure_zdotdir_file_sources \
    "$ZDOTDIR_DIR/.zlogin" \
    "$HOME/.zlogin" \
    "ZDOTDIR login. Bridges to ~/.zlogin"
}

ensure_editor_config_file() {
  [[ -f "$EDITOR_CONFIG" ]] || return 0
  cat >"$EDITOR_CONFIG" <<'EOF'
root = true

[*.{sh,zsh,bash}]
indent_style = space
indent_size = 2
EOF
}

ensure_no_sdkroot_in_zshenv() {
  [[ -f "$ZSHENV" ]] || return 0
  if grep -qE '^export SDKROOT=|^export CFLAGS=.*isysroot|^export LDFLAGS=.*isysroot' "$ZSHENV" 2>/dev/null; then
    sed -i '' \
      -e '/^export SDKROOT=/d' \
      -e '/^export CFLAGS=.*isysroot/d' \
      -e '/^export LDFLAGS=.*isysroot/d' \
      "$ZSHENV"
    echo "  Removed SDKROOT/isysroot from $ZSHENV (interactive shell init only)"
  fi
}

ensure_bootstrap_sourced_in_zshrc() {
  local source_line='[[ -f "$HOME/.config/todd/zsh/bootstrap.zsh" ]] && source "$HOME/.config/todd/zsh/bootstrap.zsh"'
  grep -Fq "bootstrap.zsh" "$ZSHRC" 2>/dev/null && return 0
  mkdir -p "$(dirname "$ZSHRC")"
  echo "  Adding bootstrap.zsh source to $ZSHRC"
  if [[ -f "$ZSHRC" ]]; then
    sed -i '' "/^export OPENPROJECTS_PATH=/a\\
\\
# bootstrap-managed machine setup (see ~/.config/bootstrap.sh)\\
$source_line
" "$ZSHRC"
  else
    echo "$source_line" >>"$ZSHRC"
  fi
}

migrate_home_zshrc_to_bootstrap() {
  [[ -f "$HOME_ZSHRC" ]] || return 0
  if ! grep -qE 'bootstrap|Homebrew/macOS build flags|Homebrew build flags' "$HOME_ZSHRC" 2>/dev/null; then
    return 0
  fi
  if ! grep -Fq "$MIGRATED_ZSHRC_MARKER" "$ZSH_BOOTSTRAP" 2>/dev/null; then
    echo "📦 Migrating shell config from ~/.zshrc to $ZSH_BOOTSTRAP ..."
    mkdir -p "$(dirname "$ZSH_BOOTSTRAP")"
    {
      echo "# bootstrap-managed shell config"
      echo "# $MIGRATED_ZSHRC_MARKER"
      # Drop the ZDOTDIR→~/.zshrc bridge stub. bootstrap.zsh is itself sourced
      # from the ZDOTDIR chain (.zshrc -> todd/zsh/zshrc -> bootstrap.zsh), so
      # copying the stub back in makes that chain re-source .zshrc and recurse.
      awk '
        /^# New shells with ZDOTDIR set read/ { skip = 1 }
        skip { if ($0 == "fi") skip = 0; next }
        { print }
      ' "$HOME_ZSHRC"
    } >>"$ZSH_BOOTSTRAP"
    cat >"$HOME_ZSHRC" <<'EOF'
# Shell config lives under ~/.config/todd/zsh/ (ZDOTDIR=~/.config/zsh in ~/.zshenv).
# Interactive startup file: ~/.config/zsh/.zshrc (sources ~/.config/todd/zsh/zshrc).
# Bootstrap-managed settings: ~/.config/todd/zsh/bootstrap.zsh
#
# New shells with ZDOTDIR set read ~/.config/zsh/.zshrc, not this file.
# Source that file so `source ~/.zshrc` and ZDOTDIR-unset shells still load
# aliases*.zsh. The guard in ~/.config/zsh/.zshrc prevents recursion.
if [[ -z ${_TODD_SOURCING_HOME_ZSHRC:-} && -f "${ZDOTDIR:-$HOME/.config/zsh}/.zshrc" ]]; then
  source "${ZDOTDIR:-$HOME/.config/zsh}/.zshrc"
fi
EOF
    echo "  Replaced ~/.zshrc with pointer stub"
  fi
}

ensure_emacs_wrappers_on_path_in_zshenv() {
  grep -Fq "$EMACS_WRAPPERS_ZSHENV_MARKER" "$ZSHENV" 2>/dev/null && return 0
  touch "$ZSHENV"
  cat >>"$ZSHENV" <<'EOF'

# Emacs wrappers on PATH (bootstrap)
# ~/.config/todd/bin/{emacs,emacsclient} run the /Applications Emacs.app (the
# Desktop-icon build), so they must come before /opt/homebrew/bin.
case ":$PATH:" in
  *":$HOME/.config/todd/bin:"*) ;;
  *) export PATH="$HOME/.config/todd/bin:$PATH" ;;
esac
EOF
  echo "  Added Emacs wrappers (~/.config/todd/bin) to the front of PATH in $ZSHENV"
}

ensure_mise_on_path_in_zshenv() {
  grep -Fq "$MISE_ZSHENV_MARKER" "$ZSHENV" 2>/dev/null && return 0
  touch "$ZSHENV"
  cat >>"$ZSHENV" <<'EOF'

# mise PATH/shims (bootstrap)
# ~/.local/bin is where `curl https://mise.run | sh` installs. Append it so a
# Homebrew mise (already on PATH via /opt/homebrew/bin) stays preferred.
# Shims are zsh-only: bootstrap.sh also sources this file from bash.
case ":$PATH:" in
  *":$HOME/.local/bin:"*) ;;
  *) export PATH="$PATH:$HOME/.local/bin" ;;
esac
if [[ -n ${ZSH_VERSION:-} ]] && command -v mise >/dev/null 2>&1; then
  eval "$(mise activate zsh --shims)"
fi
EOF
  echo "  Added mise PATH/shims to $ZSHENV"
}

# Login shells used to `eval "$(~/.local/bin/mise activate zsh)"` in ~/.zprofile,
# which pinned an old curl-installed binary ahead of Homebrew. Interactive
# activate belongs in bootstrap.zsh only.
ensure_mise_not_activated_in_zprofile() {
  local f="$HOME/.zprofile"
  [[ -f "$f" ]] || return 0
  grep -q 'mise activate' "$f" 2>/dev/null || return 0
  local tmp
  tmp="$(mktemp)"
  grep -v 'mise activate' "$f" >"$tmp"
  mv "$tmp" "$f"
  echo "  Removed mise activate from $f (interactive hook lives in $ZSH_BOOTSTRAP)"
}

# ZDOTDIR .zshrc previously copied the bootstrap.zsh activate block, so login
# interactive shells ran `mise activate` twice (or three times with .zprofile).
ensure_mise_not_duplicated_in_zdot_zshrc() {
  local f="$ZDOTDIR_DIR/.zshrc"
  [[ -f "$f" ]] || return 0
  grep -Fq "$MISE_MARKER" "$f" 2>/dev/null || return 0
  grep -Fq "$MISE_MARKER" "$ZSH_BOOTSTRAP" 2>/dev/null || return 0
  local tmp
  tmp="$(mktemp)"
  awk -v marker="$MISE_MARKER" '
    index($0, marker) { skip = 1; next }
    skip && /^fi$/ { skip = 0; next }
    skip { next }
    { print }
  ' "$f" >"$tmp"
  mv "$tmp" "$f"
  echo "  Removed duplicate mise activate from $f"
}

ensure_mise_in_shell() {
  ensure_mise_on_path_in_zshenv
  ensure_mise_not_activated_in_zprofile
  ensure_mise_not_duplicated_in_zdot_zshrc
  grep -Fq "$MISE_MARKER" "$ZSH_BOOTSTRAP" 2>/dev/null && return 0
  mkdir -p "$(dirname "$ZSH_BOOTSTRAP")"
  cat >>"$ZSH_BOOTSTRAP" <<'EOF'

# mise version manager (bootstrap)
# Interactive hook only. Non-interactive zsh gets shims from ~/.zshenv.
# Prefer `command -v` (Homebrew) over a stale ~/.local/bin/mise.
if command -v mise >/dev/null 2>&1; then
  eval "$(mise activate zsh)"
elif [[ -x "$HOME/.local/bin/mise" ]]; then
  eval "$("$HOME/.local/bin/mise" activate zsh)"
fi
EOF
  echo "  Added mise activation to $ZSH_BOOTSTRAP"
}

# --- oh-my-pi (omp) ---------------------------------------------------------
# Config root is ~/.config/omp. PI_CONFIG_DIR is a directory name under $HOME;
# omp relocates state/logs/caches under $XDG_*_HOME/omp only when that directory
# already exists, which is what keeps ~/.omp from being created at all.
OMP_CONFIG_ROOT="$HOME/.config/omp"
OMP_AGENT_DIR="$OMP_CONFIG_ROOT/agent"
OMP_DATA_DIR="$HOME/.local/share/omp"
OMP_STATE_DIR="$HOME/.local/state/omp"
OMP_CACHE_DIR="$HOME/.cache/omp"
OMP_MARKER="oh-my-pi (omp)"

ensure_omp_env_in_zshenv() {
  # XDG_CACHE_HOME is normally exported by the same file; add it if missing,
  # since omp needs all three XDG homes to stay out of ~/.omp.
  grep -Fq 'export XDG_CACHE_HOME=' "$ZSHENV" 2>/dev/null ||
    echo 'export XDG_CACHE_HOME="$HOME/.cache"' >>"$ZSHENV"

  grep -Fq "$OMP_MARKER" "$ZSHENV" 2>/dev/null && return 0
  echo "  Adding omp config root exports to $ZSHENV"
  cat >>"$ZSHENV" <<'EOF'

# oh-my-pi (omp)
# PI_CONFIG_DIR is a directory name under $HOME: the omp config root becomes
# ~/.config/omp (settings, models.yml, skills, rules, commands, prompts).
# omp only honours $XDG_DATA_HOME/$XDG_STATE_HOME/$XDG_CACHE_HOME when the
# matching "$XDG_*_HOME/omp" directory already exists, so exporting them keeps
# state (agent.db, sessions), logs, and the native-addon cache out of ~/.omp —
# which is why ~/.omp no longer needs to exist at all.
# Managed by ~/.config/bootstrap.sh (omp section).
export PI_CONFIG_DIR=".config/omp"
export XDG_DATA_HOME="$HOME/.local/share"
export XDG_STATE_HOME="$HOME/.local/state"
EOF
}

# Move one entry into directory $2. Directory trees merge: identical files are
# dropped, and a clashing name whose contents differ is parked as
# <name>.legacy-<timestamp> so nothing omp wrote is ever destroyed.
move_omp_entry() {
  local src="$1" dst="$2" name target keep
  name="$(basename "$src")"
  target="$dst/$name"
  mkdir -p "$dst"
  if [[ ! -e "$target" ]]; then
    if mv "$src" "$dst/"; then
      echo "    ${src#"$HOME"/} -> ${dst#"$HOME"/}"
    else
      echo "  ⚠️  could not move ${src#"$HOME"/} — left in place"
    fi
  elif [[ -d "$src" && -d "$target" ]]; then
    merge_omp_dir "$src" "$target"
    rmdir "$src" 2>/dev/null || true
  elif [[ -f "$src" && -f "$target" ]] && cmp -s "$src" "$target"; then
    rm -f "$src"
  else
    keep="$dst/$name.legacy-$(date +%Y%m%d-%H%M%S)"
    mv "$src" "$keep"
    echo "  ⚠️  parked ${keep#"$HOME"/} (differs from ${target#"$HOME"/})"
  fi
}

merge_omp_dir() {
  local src="$1" dst="$2" child
  shopt -s nullglob dotglob
  for child in "$src"/*; do
    move_omp_entry "$child" "$dst"
  done
  shopt -u nullglob dotglob
}

# One-time relocation of a legacy ~/.omp tree into the XDG-rooted layout.
# Destinations mirror what omp resolves at runtime (packages/utils/src/dirs.ts).
# A "<dir>/*" entry merges that directory's contents instead of nesting it.
# Anything omp does not manage is left behind and reported.
adopt_legacy_omp_dir() {
  [[ -d "$HOME/.omp" ]] || return 0
  echo "🚚 Adopting legacy ~/.omp into the XDG-rooted omp layout ..."

  local legacy_map=(
    "install-id|$OMP_CONFIG_ROOT"
    "marketplaces.json|$OMP_DATA_DIR"
    "plugins|$OMP_DATA_DIR"
    "natives|$OMP_DATA_DIR"
    "wt|$OMP_DATA_DIR"
    "remote|$OMP_DATA_DIR"
    "remote-host|$OMP_DATA_DIR"
    "python-env|$OMP_DATA_DIR"
    "browser-relay|$OMP_DATA_DIR"
    "stats.db|$OMP_DATA_DIR"
    "autoqa.db|$OMP_DATA_DIR"
    "logs|$OMP_STATE_DIR"
    "run/daemons/global|$OMP_CONFIG_ROOT/run/daemons"
    "run/collab-hosts|$OMP_CONFIG_ROOT/run"
    "run/daemons|$OMP_STATE_DIR/run"
    "run/tiny|$OMP_STATE_DIR/run"
    "run/provider-inflight|$OMP_STATE_DIR/run"
    "security|$OMP_STATE_DIR"
    "memories|$OMP_STATE_DIR"
    "autoresearch|$OMP_STATE_DIR"
    "reports|$OMP_STATE_DIR"
    "ssh-control|$OMP_STATE_DIR"
    "cache/*|$OMP_CACHE_DIR/cache"
    "gpu_cache.json|$OMP_CACHE_DIR"
    "puppeteer|$OMP_CACHE_DIR"
    "browser-profiles|$OMP_CACHE_DIR"
    "webcache|$OMP_CACHE_DIR"
    "agent/config.yml|$OMP_AGENT_DIR"
    "agent/config.yaml|$OMP_AGENT_DIR"
    "agent/config.yml.lock|$OMP_AGENT_DIR"
    "agent/models.yml|$OMP_AGENT_DIR"
    "agent/.env|$OMP_AGENT_DIR"
    "agent/mcp.json|$OMP_AGENT_DIR"
    "agent/ssh.json|$OMP_AGENT_DIR"
    "agent/lsp.json|$OMP_AGENT_DIR"
    "agent/themes|$OMP_AGENT_DIR"
    "agent/tools|$OMP_AGENT_DIR"
    "agent/commands|$OMP_AGENT_DIR"
    "agent/prompts|$OMP_AGENT_DIR"
    "agent/modules|$OMP_AGENT_DIR"
    "agent/skills|$OMP_AGENT_DIR"
    "agent/rules|$OMP_AGENT_DIR"
    "agent/hooks|$OMP_AGENT_DIR"
    "agent/agent.db|$OMP_DATA_DIR"
    "agent/agent.db-shm|$OMP_DATA_DIR"
    "agent/agent.db-wal|$OMP_DATA_DIR"
    "agent/history.db|$OMP_DATA_DIR"
    "agent/history.db-shm|$OMP_DATA_DIR"
    "agent/history.db-wal|$OMP_DATA_DIR"
    "agent/models.db|$OMP_DATA_DIR"
    "agent/models.db-shm|$OMP_DATA_DIR"
    "agent/models.db-wal|$OMP_DATA_DIR"
    "agent/sessions|$OMP_DATA_DIR"
    "agent/blobs|$OMP_DATA_DIR"
    "agent/cache/*|$OMP_CACHE_DIR/cache"
    "agent/last-changelog-version|$OMP_STATE_DIR"
    "agent/terminal-sessions|$OMP_STATE_DIR"
    "agent/secret-placeholder.key|$OMP_STATE_DIR"
    "agent/custom-session-files|$OMP_STATE_DIR"
    "agent/memories|$OMP_STATE_DIR"
    "agent/python-gateway|$OMP_STATE_DIR"
    "agent/omp-crash.log|$OMP_STATE_DIR"
    "agent/omp-debug.log|$OMP_STATE_DIR"
  )

  local entry src dst
  for entry in "${legacy_map[@]}"; do
    src="$HOME/.omp/${entry%%|*}"
    dst="${entry#*|}"
    if [[ "$src" == *'/*' ]]; then
      merge_omp_dir "${src%/\*}" "$dst"
      continue
    fi
    [[ -e "$src" ]] || continue
    move_omp_entry "$src" "$dst"
  done

  # Drop directories emptied by the moves (agent/, run/, cache/, ...).
  find "$HOME/.omp" -mindepth 1 -type d -empty -delete 2>/dev/null || true

  local leftovers=()
  shopt -s nullglob dotglob
  leftovers=("$HOME/.omp"/*)
  shopt -u nullglob dotglob

  if ((${#leftovers[@]} > 0)); then
    echo "  ⚠️  $HOME/.omp still holds entries omp does not manage — review, then remove it"
  else
    rmdir "$HOME/.omp"
    echo "  Removed empty $HOME/.omp"
  fi
}

ensure_omp_layout() {
  echo "🧠 Ensuring oh-my-pi (omp) config root at $OMP_CONFIG_ROOT ..."
  ensure_omp_env_in_zshenv
  mkdir -p "$OMP_AGENT_DIR" "$OMP_DATA_DIR" "$OMP_STATE_DIR" "$OMP_CACHE_DIR"
  # Adopt a legacy tree BEFORE seeding config.yml — otherwise the seeded file
  # would already exist and the real settings would be left behind.
  adopt_legacy_omp_dir
  if [ ! -f "$OMP_AGENT_DIR/config.yml" ]; then
    echo "📄 Creating oh-my-pi settings file ..."
    printf '{}\n' >"$OMP_AGENT_DIR/config.yml"
  fi
}

#################################
# Seed ~/.zshenv before the first Homebrew call
#################################
# `typeset -U` must be the first thing in ~/.zshenv so every later prepend or
# append (here, in ~/.zprofile's `brew shellenv`, path_helper, zshrc) drops
# repeats and keeps the first occurrence. Added to an existing file too, not
# only a new one; an older unguarded `typeset -U path PATH` seed is replaced.
ensure_path_dedupe_in_zshenv() {
  touch "$ZSHENV"
  grep -Fqx "$PATH_DEDUPE_ZSHENV_LINE" "$ZSHENV" && return 0
  local tmp
  tmp="$(mktemp)"
  {
    echo "# $PATH_DEDUPE_ZSHENV_MARKER. First occurrence wins."
    echo "# zsh-only: bootstrap.sh also sources this file from bash."
    echo "$PATH_DEDUPE_ZSHENV_LINE"
    grep -vx -e 'typeset -U path PATH' -e "# $PATH_DEDUPE_ZSHENV_MARKER. First occurrence wins." \
      -e '# zsh-only: bootstrap.sh also sources this file from bash.' "$ZSHENV" || true
  } >"$tmp"
  # Write in place (not mv) so the file keeps its permissions.
  cat "$tmp" >"$ZSHENV"
  rm -f "$tmp"
  echo "  Added PATH/FPATH de-duplication (typeset -U) to the top of $ZSHENV"
}
ensure_path_dedupe_in_zshenv

# Machine-wide env written to ~/.zshenv so it is present in every shell *and*
# in this bootstrap process — including the very first run, before any
# interactive shell has loaded the config.
HOMEBREW_ENV_LINES=(
  'export XDG_CONFIG_HOME="$HOME/.config"'
  'export XDG_CACHE_HOME="$HOME/.cache"'
  'export HOMEBREW_CACHE="$XDG_CACHE_HOME/Homebrew"'
  'export HOMEBREW_NO_AUTO_UPDATE=1'
  'export HOMEBREW_API_DOMAIN="https://formulae.brew.sh/api"'
)

for line in "${HOMEBREW_ENV_LINES[@]}"; do
  grep -Fqx "$line" "$ZSHENV" || echo "$line" >>"$ZSHENV"
done

# Load the seeded env (and PATH) now, so every `brew` command below sees it.
load_shell_env

# Install Homebrew on a brand-new machine, then resolve its prefix below.
ensure_homebrew_installed

#################################
# Detect Homebrew prefix (ARM / Intel safe)
#################################
BREW_PREFIX="$(brew --prefix)"
echo "🍺 Homebrew prefix: $BREW_PREFIX"

#################################
# Setup and load zshenv
#################################
echo "🛣️  Ensuring Homebrew is first in PATH and configuring Homebrew..."
if ! grep -Fqs "$BREW_PREFIX/bin" "$ZSHENV" 2>/dev/null; then
  echo "export PATH=\"$BREW_PREFIX/bin:\$PATH\"" >>"$ZSHENV"
fi

ensure_zdotdir_in_zshenv
ensure_zdotdir_startup_files
ensure_editor_config_file
ensure_no_sdkroot_in_zshenv
ensure_emacs_wrappers_on_path_in_zshenv
migrate_home_zshrc_to_bootstrap
ensure_bootstrap_sourced_in_zshrc

# Re-load so the PATH/XDG lines appended to ~/.zshenv above take effect here.
load_shell_env

resolve_macos_compiler() {
  local role="$1"
  local current=""

  if [ "$role" = "CC" ]; then
    current="${CC:-}"
  else
    current="${CXX:-}"
  fi

  if [ -n "$current" ] && [ -x "$current" ]; then
    printf '%s\n' "$current"
    return 0
  fi

  local gcc_ver
  gcc_ver="$(brew list --versions gcc 2>/dev/null | awk '{print $2}' | cut -d. -f1)"
  if [ -n "$gcc_ver" ]; then
    local brew_bin="${BREW_PREFIX}/bin/$([ "$role" = "CC" ] && echo "gcc-${gcc_ver}" || echo "g++-${gcc_ver}")"
    if [ -x "$brew_bin" ]; then
      printf '%s\n' "$brew_bin"
      return 0
    fi
  fi

  if [ "$role" = "CC" ]; then
    xcrun --find cc 2>/dev/null || echo clang
  else
    xcrun --find c++ 2>/dev/null || echo clang++
  fi
}

export_macos_build_env() {
  [[ "$(uname -s)" != Darwin ]] && return 0

  local sdk
  sdk="$(xcrun --sdk macosx --show-sdk-path 2>/dev/null || true)"
  if [ -n "$sdk" ]; then
    export SDKROOT="$sdk"
  fi

  export CC="$(resolve_macos_compiler CC)"
  export CXX="$(resolve_macos_compiler CXX)"
  export CPPFLAGS="${CPPFLAGS:+$CPPFLAGS }-I${BREW_PREFIX:-$(brew --prefix)}/include"
  export LDFLAGS="${LDFLAGS:+$LDFLAGS }-L${BREW_PREFIX:-$(brew --prefix)}/lib"
  export PKG_CONFIG_PATH="${BREW_PREFIX:-$(brew --prefix)}/opt/boost/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"

  # Deduplicate LIBRARY_PATH to avoid duplicate -rpath warnings from ld
  if [ -n "${LIBRARY_PATH:-}" ]; then
    local deduped
    deduped="$(echo "$LIBRARY_PATH" | tr ':' '\n' | awk '!seen[$0]++' | tr '\n' ':' | sed 's/:$//')"
    export LIBRARY_PATH="$deduped"
  fi
}

verify_macos_compiler() {
  [[ "$(uname -s)" != Darwin ]] && return 0

  if ! xcode-select -p >/dev/null 2>&1; then
    echo "❌ Xcode Command Line Tools are not installed."
    echo "   Run: xcode-select --install"
    note_shell_init_for_builds
    return 1
  fi

  local sdk="${SDKROOT:-$(xcrun --sdk macosx --show-sdk-path 2>/dev/null || true)}"
  if [ -z "$sdk" ] || [ ! -f "$sdk/usr/include/stdlib.h" ]; then
    echo "❌ macOS SDK headers not found (stdlib.h missing)."
    echo "   SDK path: ${sdk:-<none>}"
    note_shell_init_for_builds
    return 1
  fi

  return 0
}

ensure_macos_build_env_in_shell() {
  echo "🛠️ Verify build env vars ..."
  [[ "$(uname -s)" != Darwin ]] && return 0

  if grep -Fq "$BUILD_FLAGS_MARKER" "$ZSH_BOOTSTRAP" 2>/dev/null ||
    grep -q 'Homebrew build flags' "$ZSH_BOOTSTRAP" 2>/dev/null; then
    return 0
  fi

  mkdir -p "$(dirname "$ZSH_BOOTSTRAP")"
  cat >>"$ZSH_BOOTSTRAP" <<EOF

# $BUILD_FLAGS_MARKER
if [[ "\$(uname -s)" == Darwin ]]; then
  [[ -z "\$SDKROOT" ]] && export SDKROOT="\$(xcrun --sdk macosx --show-sdk-path 2>/dev/null)"
  if [[ -n "\$SDKROOT" ]]; then
    [[ " \$CFLAGS " != *" -isysroot "* ]] && export CFLAGS="-isysroot \$SDKROOT"
    [[ " \$LDFLAGS " != *" -isysroot "* ]] && export LDFLAGS="\${LDFLAGS:+\$LDFLAGS }-isysroot \$SDKROOT"
  fi
  [[ " \$CPPFLAGS " != *" -I${BREW_PREFIX}/include "* ]] && \
    export CPPFLAGS="\${CPPFLAGS:+\$CPPFLAGS }-I${BREW_PREFIX}/include"
  [[ " \$LDFLAGS " != *" -L${BREW_PREFIX}/lib "* ]] && \
    export LDFLAGS="\${LDFLAGS:+\$LDFLAGS }-L${BREW_PREFIX}/lib"
  [[ ":\$PKG_CONFIG_PATH:" != *":${BREW_PREFIX}/opt/boost/lib/pkgconfig:"* ]] && \
    export PKG_CONFIG_PATH="${BREW_PREFIX}/opt/boost/lib/pkgconfig\${PKG_CONFIG_PATH:+:\$PKG_CONFIG_PATH}"
fi
EOF
  echo "  Added macOS build env vars to $ZSH_BOOTSTRAP"
  note_shell_init_for_builds
}

# Keep ~/.zshenv CC/CXX and gcc lib paths aligned with the installed Homebrew gcc.
ensure_gcc_build_env_in_zshenv() {
  [[ "$(uname -s)" != Darwin ]] && return 0

  local gcc_ver
  gcc_ver="$(brew list --versions gcc 2>/dev/null | awk '{print $2}' | cut -d. -f1)"
  if [ -z "$gcc_ver" ]; then
    return 0
  fi

  local gcc_bin="${BREW_PREFIX}/bin/gcc-${gcc_ver}"
  local gxx_bin="${BREW_PREFIX}/bin/g++-${gcc_ver}"
  local gcc_lib="${BREW_PREFIX}/lib/gcc/${gcc_ver}"
  if [ ! -x "$gcc_bin" ]; then
    return 0
  fi

  local old_cc="${CC:-}"
  if [ -f "$ZSHENV" ] && grep -q '^export CC=' "$ZSHENV" 2>/dev/null; then
    sed -i '' \
      -e "s|^export CC=.*|export CC=${gcc_bin}|" \
      -e "s|^export CXX=.*|export CXX=${gxx_bin}|" \
      -e "s|${BREW_PREFIX}/lib/gcc/[0-9][0-9]*|${gcc_lib}|g" \
      "$ZSHENV"
  fi

  export CC="$gcc_bin"
  export CXX="$gxx_bin"
  if [ -n "${LIBRARY_PATH:-}" ]; then
    export LIBRARY_PATH="$(echo "$LIBRARY_PATH" | sed "s|${BREW_PREFIX}/lib/gcc/[0-9][0-9]*|${gcc_lib}|g")"
  else
    export LIBRARY_PATH="$gcc_lib"
  fi
  if [ -n "${LD_LIBRARY_PATH:-}" ]; then
    export LD_LIBRARY_PATH="$(echo "$LD_LIBRARY_PATH" | sed "s|${BREW_PREFIX}/lib/gcc/[0-9][0-9]*|${gcc_lib}|g")"
  fi

  if [ -n "$old_cc" ] && [ "$old_cc" != "$gcc_bin" ] && [ ! -x "$old_cc" ]; then
    echo "⚠️  Stale CC ($old_cc) — updated to $gcc_bin"
  fi
  echo "✅ GCC build env synced to gcc-${gcc_ver}"
}

# Ensure gcc and libgccjit are built from source so libemutls_w.a is present.
# Homebrew bottles for Apple Silicon omit this runtime lib, breaking native comp.
# Only rebuilds if libemutls_w.a is genuinely missing to avoid wasting time on
# repeat runs.
ensure_gcc_emutls() {
  [[ "$(uname -s)" != Darwin ]] && return 0

  local gcc_ver
  gcc_ver="$(brew list --versions gcc 2>/dev/null | awk '{print $2}' | cut -d. -f1)"
  if [ -z "$gcc_ver" ]; then
    echo "⚠️  gcc not yet installed — skipping emutls check (will recheck after brew bundle)"
    return 0
  fi

  local gcc_arch
  gcc_arch="$(/opt/homebrew/bin/gcc-${gcc_ver} -dumpmachine 2>/dev/null || true)"
  if [ -z "$gcc_arch" ]; then
    echo "⚠️  Could not determine gcc target arch — skipping emutls check"
    return 0
  fi

  local emutls_path="/opt/homebrew/lib/gcc/current/gcc/${gcc_arch}/${gcc_ver}/libemutls_w.a"

  if [ -f "$emutls_path" ]; then
    echo "✅ libemutls_w.a already present — skipping gcc source build"
    return 0
  fi

  echo "⚠️  libemutls_w.a missing (Homebrew bottle omits it)."
  echo "🔨 Building gcc + libgccjit from source (~30-60 min)..."
  brew reinstall --build-from-source gcc || true
  brew reinstall --build-from-source libgccjit || true
  brew link --overwrite libgccjit || true

  if [ -f "$emutls_path" ]; then
    echo "✅ libemutls_w.a now present after source build"
  else
    echo "❌ libemutls_w.a still missing after source build."
    echo "   Native compilation will likely fail."
    echo "   Check: find /opt/homebrew/Cellar/gcc -name 'libemutls_w.a'"
  fi
}

# Homebrew only ever creates symlinks directly under opt/ (into Cellar). A real
# directory there — e.g. a leftover manual shim like opt/jpeg/lib — is never
# managed by brew and makes upgrades die with
# "Error: Directory not empty @ dir_s_rmdir - <prefix>/opt/<formula>".
prune_stale_brew_opt_dirs() {
  local opt_root="$BREW_PREFIX/opt"
  [ -d "$opt_root" ] || return 0

  local path
  while IFS= read -r -d '' path; do
    echo "⚠️  Removing stale directory $path (opt entries must be symlinks; real dirs break brew upgrades)"
    rm -rf "$path"
  done < <(find "$opt_root" -mindepth 1 -maxdepth 1 -type d -print0)
}

echo "🧠 Bootstrapping system..."

#################################
# Set defaults on macOS
#################################
if command -v defaults >/dev/null 2>&1; then
  defaults write com.apple.dock expose-group-apps -bool true && killall Dock || true
  defaults write com.apple.spaces spans-displays -bool true && killall SystemUIServer || true
  defaults write com.apple.WindowManager GloballyEnabled -bool false || true
  defaults write -g NSWindowShouldDragOnGesture -bool true || true
  defaults write -g NSAutomaticWindowAnimationsEnabled -bool false || true
  defaults write org.hammerspoon.Hammerspoon MJConfigFile "~/.config/todd/hammerspoon/init.lua" || true
fi

#################################
# Install Brewfile deps
#################################
echo "📌 Ensuring d12frosted/emacs-plus tap..."
brew trust d12frosted/emacs-plus
brew trust nikitabobko/tap
brew tap d12frosted/emacs-plus 2>/dev/null || true

echo "🔄 Updating Homebrew..."
brew update

echo "🧹 Pruning stale Homebrew opt directories..."
prune_stale_brew_opt_dirs

echo "📦 Installing Homebrew packages..."
# Allow emacs-plus link conflict — we force-link the desired keg immediately after
brew bundle --file="./Brewfile" || true

# rulesync ships a new release several times a day, so `brew bundle` would try to
# upgrade it on every run. That upgrade is a large download (a ~12 MB bottle, or
# a ~120 MB `npm install` source build while the newest version's bottle has not
# landed) and can stall indefinitely on a slow connection. Pin it at its
# bottle-installed version so bootstrap stays fast and non-interactive; pinning
# never blocks the initial install, only subsequent upgrades.
brew pin rulesync 2>/dev/null || true

# Homebrew reports a keg "already linked" via opt/emacs-plus even when bin/emacs
# still belongs to another emacs-plus@N keg. Homebrew's own linked-keg record is
# $BREW_PREFIX/var/homebrew/linked/<formula>, a symlink to the linked keg, so it
# is both the test and the fix: when $EMACS_PACKAGE is the recorded keg and no
# other emacs-plus keg is recorded, there is nothing to unlink or link and this
# stays silent.
ensure_emacs_plus_linked() {
  local versions keg_dir linked_record linked_dir shadows keg
  versions="$(brew list --versions "$EMACS_PACKAGE" 2>/dev/null || true)"
  if [ -z "$versions" ]; then
    echo "❌ $EMACS_PACKAGE is not installed (brew bundle failed)."
    exit 1
  fi

  linked_dir="$BREW_PREFIX/var/homebrew/linked"
  linked_record="$linked_dir/$EMACS_PACKAGE"
  # brew --cellar <formula> prints that formula's cellar dir, name included.
  keg_dir="$(brew --cellar "$EMACS_PACKAGE")/$(echo "$versions" | awk '{print $2}')"

  shadows=""
  while IFS= read -r keg; do
    if [ -n "$keg" ] && [ "$keg" != "$EMACS_PACKAGE" ] && [ -L "$linked_dir/$keg" ]; then
      shadows="$shadows $keg"
    fi
  done < <(brew list --formula | grep '^emacs-plus' || true)

  if [ -z "$shadows" ] && [ "$linked_record" -ef "$keg_dir" ]; then
    return 0
  fi

  echo "🔗 Linking $EMACS_PACKAGE as the active Emacs..."
  for keg in $shadows; do
    echo "  Unlinking $keg so it cannot shadow $EMACS_PACKAGE"
    brew unlink "$keg" || true
  done

  brew unlink "$EMACS_PACKAGE" &>/dev/null || true
  if ! brew link --overwrite "$EMACS_PACKAGE"; then
    echo "❌ Failed to link $EMACS_PACKAGE"
    exit 1
  fi
}

# emacs-plus@N is versioned per Emacs major, so a newer Emacs arrives as a new
# formula (emacs-plus@32) instead of an upgrade of the current keg: `brew
# outdated` never reports it. $EMACS_PACKAGE is a floor (32+), not a pin. Adopt
# the newest installed emacs-plus@N at or above that floor so an upgrade
# accepted below sticks on later runs without rewriting this script.
adopt_newest_installed_emacs_plus() {
  local pkg major best="$EMACS_PACKAGE" best_major="${EMACS_PACKAGE##*@}"
  if [ "$best_major" -lt "$EMACS_MAJOR_FLOOR" ]; then
    best="emacs-plus@${EMACS_MAJOR_FLOOR}"
    best_major="$EMACS_MAJOR_FLOOR"
  fi
  while IFS= read -r pkg; do
    major="${pkg#emacs-plus@}"
    case "$major" in ''|*[!0-9]*) continue ;; esac
    if [ "$major" -ge "$EMACS_MAJOR_FLOOR" ] && [ "$major" -gt "$best_major" ]; then
      best="$pkg"
      best_major="$major"
    fi
  done < <(brew list --formula 2>/dev/null | grep '^emacs-plus@' || true)
  EMACS_PACKAGE="$best"
}

# Drop emacs-plus@N kegs below the floor so they cannot shadow 32+.
prune_older_emacs_plus_kegs() {
  local pkg major
  while IFS= read -r pkg; do
    major="${pkg#emacs-plus@}"
    case "$major" in ''|*[!0-9]*) continue ;; esac
    if [ "$major" -lt "$EMACS_MAJOR_FLOOR" ]; then
      echo "🧹 Uninstalling $pkg (Emacs $major is below floor ${EMACS_MAJOR_FLOOR}+)"
      brew uninstall --formula --ignore-dependencies "$pkg" || true
    fi
  done < <(brew list --formula 2>/dev/null | grep '^emacs-plus@' || true)
}

# Newest emacs-plus@N the tap ships, read from the tap checkout `brew update`
# refreshed above. Prints nothing when that cannot be determined.
newest_available_emacs_plus() {
  local formula major best="" best_major=0
  for formula in "$BREW_PREFIX"/Library/Taps/d12frosted/homebrew-emacs-plus/Formula/emacs-plus@*.rb; do
    [ -f "$formula" ] || continue
    formula="$(basename "$formula" .rb)"
    major="${formula#emacs-plus@}"
    case "$major" in ''|*[!0-9]*) continue ;; esac
    if [ "$major" -gt "$best_major" ]; then
      best="$formula"
      best_major="$major"
    fi
  done
  if [ -n "$best" ]; then
    printf '%s\n' "$best"
  fi
}

# Offer a newer Emacs major when the tap has one. Stays silent — no output, no
# prompt, no action — when the installed Emacs is already the newest major or
# this run is not interactive. The superseded keg is unlinked by
# ensure_emacs_plus_linked below, which links $EMACS_PACKAGE in its place.
maybe_upgrade_emacs_plus() {
  local latest answer="n"
  latest="$(newest_available_emacs_plus)"
  [ -n "$latest" ] || return 0
  [ "${latest##*@}" -gt "${EMACS_PACKAGE##*@}" ] || return 0

  if [ -t 0 ]; then
    echo "⬆️  $latest is available (running $EMACS_PACKAGE)."
    read -rp "   Install $latest and make it the active Emacs? [y/N] " answer || true
  fi
  [[ "$answer" =~ ^[Yy]$ ]] || return 0

  echo "📦 Installing $latest..."
  if ! brew install "$latest"; then
    echo "❌ Failed to install $latest; keeping $EMACS_PACKAGE"
    return 0
  fi
  EMACS_PACKAGE="$latest"
}

adopt_newest_installed_emacs_plus
maybe_upgrade_emacs_plus
prune_older_emacs_plus_kegs
ensure_emacs_plus_linked

#################################
# Install ClickHouse
#################################
if ! command -v clickhouse >/dev/null 2>&1; then
  echo "🗄️ Installing ClickHouse..."
  curl https://clickhouse.com/cli | sh
  clickhousectl local use stable
else
  echo "🗄️ clickhouse command is available"
fi
# silently deal with any quarantine of clickhouse binary if it exists
CLICKHOUSE_BIN="$(command -v clickhouse 2>/dev/null || true)"
if [ -n "$CLICKHOUSE_BIN" ]; then
  xattr -d com.apple.quarantine "$CLICKHOUSE_BIN" &>/dev/null || true
fi

#################################
# Ensure gcc has libemutls_w.a
# (Homebrew bottles omit it; source build required for native comp)
#################################
ensure_gcc_emutls
ensure_gcc_build_env_in_zshenv

#################################
# Set globals for git
#################################
echo "🔀 Configure git ..."
git config --global status.submoduleSummary true
git config --global push.autoSetupRemote true
GITIGNORE_FILEPATH="$HOME/.gitignore_global"
git config --global core.excludesfile "$GITIGNORE_FILEPATH"
if [ ! -f "$GITIGNORE_FILEPATH" ]; then
  echo "  create $GITIGNORE_FILEPATH"
  cat >>"$GITIGNORE_FILEPATH" <<'EOF'
# ==========================================
# Operating System Temporary / Junk Files
# ==========================================

# macOS Specific
.DS_Store
.AppleDouble
.LSOverride
._*

# Windows Specific
Thumbs.db
Thumbs.db:encryptable
ehthumbs.db
Desktop.ini
$RECYCLE.BIN/
*.lnk

# Linux Specific
*~
.directory
.Trash-*
.fuse_hidden*

# ==========================================
# Optional: Common IDE / Editor Junk
# ==========================================
.vscode/
.idea/
*.swp
*.swo
*~
#*#
.elc
*.swp

# Local env files
.env
.env.local
EOF
fi

#################################
# Verify correct Emacs is used
#################################
echo "🧪 Verifying Emacs path..."
if ! command -v emacs >/dev/null 2>&1; then
  echo "❌ emacs not found in PATH"
  exit 1
fi

EMACS_ON_PATH="$(command -v emacs)"
if [[ "$EMACS_ON_PATH" == "/usr/bin/emacs" ]]; then
  echo "❌ Wrong Emacs (system stub). Homebrew Emacs is not first in PATH."
  echo "   Check your shell init files (.zshenv, .config/zsh/.zprofile, .config/todd/zsh/)."
  exit 1
fi

# PATH emacs is normally the ~/.config/todd/bin wrapper for /Applications/Emacs.app,
# which is only recopied from the keg further down. Verify the Homebrew keg itself.
EMACS_BIN="$BREW_PREFIX/bin/emacs"
if [ ! -x "$EMACS_BIN" ]; then
  echo "❌ $EMACS_BIN not found; $EMACS_PACKAGE is not linked"
  exit 1
fi
EMACS_REAL="$(python3 -c 'import os,sys; print(os.path.realpath(sys.argv[1]))' "$EMACS_BIN")"
echo "➡ emacs on PATH: $EMACS_ON_PATH"
echo "➡ Homebrew emacs: $EMACS_BIN -> $EMACS_REAL"

if [[ "$EMACS_REAL" != *"/Cellar/${EMACS_PACKAGE}/"* ]]; then
  echo "❌ emacs resolved to $EMACS_REAL, expected $EMACS_PACKAGE"
  echo "   Another keg is still owning $(brew --prefix)/bin/emacs."
  exit 1
fi

EMACS_MAJOR="$("$EMACS_BIN" --batch --eval '(princ emacs-major-version)' 2>/dev/null || true)"
EMACS_EXPECTED_MAJOR="${EMACS_PACKAGE##*@}"
case "$EMACS_MAJOR" in ''|*[!0-9]*)
  echo "❌ emacs-major-version is ${EMACS_MAJOR:-unknown}, expected ${EMACS_MAJOR_FLOOR}+"
  exit 1
  ;;
esac
if [ "$EMACS_MAJOR" -lt "$EMACS_MAJOR_FLOOR" ]; then
  echo "❌ emacs-major-version is $EMACS_MAJOR, expected ${EMACS_MAJOR_FLOOR}+"
  exit 1
fi
if [ "$EMACS_MAJOR" != "$EMACS_EXPECTED_MAJOR" ]; then
  echo "❌ emacs-major-version is $EMACS_MAJOR, expected $EMACS_EXPECTED_MAJOR"
  exit 1
fi

# emacs-plus links against keg-only libs that brew cleanup may remove.
ensure_emacs_runtime_deps() {
  [[ "$(uname -s)" != Darwin ]] && return 0

  echo "🔗 Ensuring Emacs runtime libraries..."
  local dep missing=()
  # keg-only libs emacs-plus commonly links against even when not declared
  for dep in jpeg zlib tree-sitter; do
    if ! brew list "$dep" &>/dev/null; then
      missing+=("$dep")
    fi
  done
  # brew cleanup can drop declared runtime deps (webp, libtiff, ...)
  while IFS= read -r dep; do
    [ -z "$dep" ] && continue
    missing+=("$dep")
  done < <(brew missing "$EMACS_PACKAGE" 2>/dev/null || true)

  if [ "${#missing[@]}" -gt 0 ]; then
    echo "  Installing missing Emacs runtime deps: ${missing[*]}"
    brew install "${missing[@]}"
  fi

  if ! "$EMACS_BIN" --batch --eval '(message "ok")' &>/dev/null; then
    echo "❌ Emacs failed to launch (missing dylibs?)."
    echo "   Try: brew reinstall $EMACS_PACKAGE"
    exit 1
  fi
  echo "✅ Emacs runtime libraries OK"
}

ensure_emacs_runtime_deps

# Best of the emacs-plus caveats: keep the formula (`emacs` on PATH, native-comp,
# tree-sitter, build.yml patches/icons) and still get Dock/Spotlight/Launchpad
# icons. The emacs-plus-app cask drops apps in /Applications natively but cannot
# coexist with the formula. Symlinks follow upgrades, but Spotlight may hide
# them. Copies show as real applications; after each formula upgrade remove
# them and copy Emacs.app and Emacs Client.app again.
remove_conflicting_emacs_plus_app_casks() {
  [[ "$(uname -s)" != Darwin ]] && return 0

  local cask
  while IFS= read -r cask; do
    [ -z "$cask" ] && continue
    echo "🧹 Uninstalling cask $cask"
    echo "   (formula + cask is unsupported; /Applications will get copies of $EMACS_PACKAGE)"
    brew uninstall --cask --force "$cask" || true
  done < <(brew list --cask 2>/dev/null | grep '^emacs-plus-app' || true)
}

emacs_app_copy_is_current() {
  local src="$1" dst="$2"
  local src_plist="$src/Contents/Info.plist"
  local dst_plist="$dst/Contents/Info.plist"
  local exe src_ver dst_ver icns

  [ -d "$dst" ] && [ ! -L "$dst" ] || return 1
  [ -f "$src_plist" ] && [ -f "$dst_plist" ] || return 1

  src_ver="$(/usr/libexec/PlistBuddy -c 'Print :CFBundleVersion' "$src_plist" 2>/dev/null || true)"
  dst_ver="$(/usr/libexec/PlistBuddy -c 'Print :CFBundleVersion' "$dst_plist" 2>/dev/null || true)"
  [ -n "$src_ver" ] && [ "$src_ver" = "$dst_ver" ] || return 1

  exe="$(/usr/libexec/PlistBuddy -c 'Print :CFBundleExecutable' "$src_plist" 2>/dev/null || true)"
  [ -n "$exe" ] || return 1
  cmp -s "$src/Contents/MacOS/$exe" "$dst/Contents/MacOS/$exe" || return 1

  for icns in Emacs.icns applet.icns; do
    if [ -f "$src/Contents/Resources/$icns" ]; then
      cmp -s "$src/Contents/Resources/$icns" "$dst/Contents/Resources/$icns" || return 1
    fi
  done
}

register_macos_app() {
  local app="$1"
  local lsregister="/System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister"

  xattr -dr com.apple.quarantine "$app" &>/dev/null || true
  touch "$app"
  if [ -x "$lsregister" ]; then
    "$lsregister" -f "$app" &>/dev/null || true
  fi
  mdimport "$app" &>/dev/null || true
}

install_emacs_apps_to_applications() {
  [[ "$(uname -s)" != Darwin ]] && return 0

  local src_root name src dst

  src_root="$(brew --prefix "$EMACS_PACKAGE" 2>/dev/null || true)"
  if [ -z "$src_root" ] || [ ! -d "$src_root/Emacs.app" ]; then
    echo "⚠️  Emacs.app not found under $EMACS_PACKAGE; skipping /Applications install"
    return 0
  fi

  for name in "Emacs.app" "Emacs Client.app"; do
    src="$src_root/$name"
    dst="/Applications/$name"
    if [ ! -d "$src" ]; then
      echo "⚠️  $name not found under $EMACS_PACKAGE"
      continue
    fi

    if emacs_app_copy_is_current "$src" "$dst"; then
      echo "✅ $dst already matches $EMACS_PACKAGE"
      continue
    fi

    echo "📎 Installing $name into /Applications (copy so macOS shows the app icon)..."
    # Caveats: after each upgrade remove the copy, then copy it again.
    # Never ditto/cp into a symlink — that writes through into the Cellar.
    rm -rf "$dst"
    if [ -e "$dst" ]; then
      echo "❌ Could not replace $dst (quit Emacs and retry)"
      exit 1
    fi
    if ! /usr/bin/ditto "$src" "$dst"; then
      echo "❌ Failed to copy $name to /Applications"
      exit 1
    fi
    register_macos_app "$dst"
    echo "✅ $dst"
  done
}

remove_conflicting_emacs_plus_app_casks
ensure_emacs_plus_linked
install_emacs_apps_to_applications

#################################
# Ensure fonts are registered (macOS)
#################################
echo "🔤 Verifying fonts..."
if system_profiler SPFontsDataType | grep -q "Fira Sans"; then
  echo "✔︎ Fira Sans already detected"
elif ls "$HOME/Library/Fonts"/FiraSans*.otf >/dev/null 2>&1; then
  echo "✔︎ Fira Sans files present; if not visible in apps, open Font Book or log out and back in"
else
  echo "⚠️  Fira Sans not installed — reinstalling..."
  brew reinstall --cask font-fira-sans
fi

#################################
# Install Symbola font for Doom Emacs
# (special step since removed from Homebrew)
#################################
echo "🔤 Ensuring Symbola font is installed (for Doom doctor)..."

FONT_DIR="$HOME/Library/Fonts"
SYMBOLA_PATH="$FONT_DIR/Symbola.ttf"

mkdir -p "$FONT_DIR"

is_valid_font_file() {
  local f="$1"
  [ -s "$f" ] || return 1
  file "$f" 2>/dev/null | grep -qiE 'truetype|opentype|font data|sfnt'
}

download_symbola() {
  local url="$1"
  echo "⬇️  Trying $url ..."
  curl -fsSL "$url" -o "$SYMBOLA_PATH.tmp" 2>/dev/null &&
    mv "$SYMBOLA_PATH.tmp" "$SYMBOLA_PATH"
}

if [ ! -f "$SYMBOLA_PATH" ]; then
  # Primary: a real raw file path on GitHub — NOT the bare domain
  download_symbola "https://raw.githubusercontent.com/zhm/symbola/master/fonts/Symbola.ttf"

  if ! is_valid_font_file "$SYMBOLA_PATH"; then
    echo "⚠️  Primary source failed or returned an invalid file — trying fallback..."
    rm -f "$SYMBOLA_PATH" "$SYMBOLA_PATH.tmp"
    # Fallback: official dn-works.com zip
    TMP_ZIP="$(mktemp -d)/symbola.zip"
    if curl -fsSL "https://dn-works.com/wp-content/uploads/2020/UFAS-Fonts/Symbola.zip" -o "$TMP_ZIP" &&
      unzip -qo "$TMP_ZIP" -d "$(dirname "$TMP_ZIP")"; then
      find "$(dirname "$TMP_ZIP")" -iname "Symbola.ttf" -exec cp {} "$SYMBOLA_PATH" \;
    fi
  fi

  if is_valid_font_file "$SYMBOLA_PATH"; then
    echo "✅ Symbola font downloaded successfully"
    echo "🔄 Rebuilding macOS font cache..."
    sudo atsutil databases -remove >/dev/null 2>&1
    atsutil server -shutdown >/dev/null 2>&1
    atsutil server -ping >/dev/null 2>&1
    echo "✅ Symbola font activated"
  else
    echo "❌ All downloads failed — please manually download from https://dn-works.com"
    rm -f "$SYMBOLA_PATH" "$SYMBOLA_PATH.tmp"
  fi
else
  echo "✅ Symbola font already installed"
fi

#################################
# Clone Doom Emacs
#################################
# One Doom checkout, inside the chemacs2 dir (~/.config/emacs). chemacs2 is the
# profile switcher: its "default" profile in ~/.emacs-profiles.el points here.
# Do not create ~/.emacs.d — Emacs would load it instead of ~/.config/emacs and
# bypass chemacs2. The chemacs2 step below copies its files in next to Doom.
DOOM_DIR="$HOME/.config/emacs/doom-emacs"

if [ ! -d "$DOOM_DIR" ]; then
  echo "😈 Cloning Doom Emacs..."
  git clone --depth 1 https://github.com/doomemacs/doomemacs "$DOOM_DIR"
elif [ ! -f "$DOOM_DIR/early-init.el" ]; then
  echo "⚠️  Doom install appears incomplete (missing early-init.el) — re-cloning..."
  rm -rf "$DOOM_DIR"
  git clone --depth 1 https://github.com/doomemacs/doomemacs "$DOOM_DIR"
else
  echo "😈 Doom Emacs already present"
fi

#################################
# Clone doom-meow
#################################
if [ ! -d "$DOOM_DIR/modules/editor/meow" ]; then
  echo "🐱 Cloning doom-meow module..."
  mkdir -p "$DOOM_DIR/modules/editor"
  git clone https://github.com/meow-edit/doom-meow "$DOOM_DIR/modules/editor/meow"
fi

#################################
# Doom install + sync
#################################
echo "🔥 Installing Doom packages..."

DOOM_BIN="$DOOM_DIR/bin"

# Doom CLI on PATH in every shell via ~/.zshenv (untracked), written with a
# literal $HOME so no machine-specific path lands in the tracked bootstrap.zsh.
DOOM_BIN_REL="${DOOM_BIN#"$HOME"/}"
if ! grep -Fqs "$DOOM_BIN_REL" "$ZSHENV" 2>/dev/null; then
  echo "path+=(\"\$HOME/$DOOM_BIN_REL\")" >>"$ZSHENV"
fi

# Drop PATH lines for the retired ~/.config/doom-emacs checkout (any user's
# home), which older runs and append_path wrote to these files.
remove_stale_doom_bin_paths() {
  local f
  for f in "$ZSH_BOOTSTRAP" "$ZSHENV" "$HOME/.zprofile" "$ZDOTDIR_DIR/.zprofile"; do
    [[ -f "$f" ]] || continue
    if grep -Eq '^path\+=\(?"?[^[:space:]]*/\.config/doom-emacs/bin"?\)?$' "$f"; then
      sed -i '' -E '/^path\+=\(?"?[^[:space:]]*\/\.config\/doom-emacs\/bin"?\)?$/d' "$f"
      echo "  Removed stale ~/.config/doom-emacs/bin PATH line(s) from $f"
    fi
  done
}
remove_stale_doom_bin_paths

# Set LIBRARY_PATH so libgccjit's embedded gcc driver can find libemutls_w.a.
# The file lives in the arch/version subdir, not the top-level current/ dir.
GCC_VER="$(brew list --versions gcc | awk '{print $2}' | cut -d. -f1)"
GCC_ARCH="$(/opt/homebrew/bin/gcc-${GCC_VER} -dumpmachine)"
GCC_LIB_BASE="/opt/homebrew/lib/gcc/current"
GCC_LIB_FULL="${GCC_LIB_BASE}/gcc/${GCC_ARCH}/${GCC_VER}"

if [ -d "$GCC_LIB_FULL" ]; then
  LIBRARY_PATH="${LIBRARY_PATH:-}"
  export LIBRARY_PATH="${GCC_LIB_FULL}:${GCC_LIB_BASE}${LIBRARY_PATH:+:$LIBRARY_PATH}"
  # Persist both paths to bootstrap.zsh so interactive Emacs also gets them
  if ! grep -Fq "gcc/current/gcc/${GCC_ARCH}" "$ZSH_BOOTSTRAP" 2>/dev/null; then
    cat >>"$ZSH_BOOTSTRAP" <<EOF

# GCC runtime libs for libgccjit native compilation (bootstrap)
export LIBRARY_PATH="${GCC_LIB_FULL}:${GCC_LIB_BASE}\${LIBRARY_PATH:+:\$LIBRARY_PATH}"
EOF
  fi
  echo "✅ LIBRARY_PATH set for GCC ${GCC_VER} (${GCC_ARCH})"
else
  echo "⚠️  GCC lib dir not found: ${GCC_LIB_FULL}"
  echo "   Native compilation may fail. Try: brew reinstall --build-from-source gcc"
fi

# -! auto-accepts "Emacs version has changed; rebuild packages?"
"$DOOM_BIN/doom" install -!
"$DOOM_BIN/doom" sync -!

#################################
# Build emacs-libvterm module
#################################
ensure_macos_build_env_in_shell

EMACS_VER="$(emacs --batch --eval '(princ emacs-version)' 2>/dev/null)"
VTERM_BUILD_DIR="${DOOM_DIR}/.local/straight/build-${EMACS_VER}/vterm"
VTERM_REPO_DIR="${DOOM_DIR}/.local/straight/repos/emacs-libvterm"

# If build dir doesn't exist yet, run doom sync to populate it then try again
if [ ! -d "$VTERM_BUILD_DIR" ] && [ -d "$VTERM_REPO_DIR" ]; then
  echo "🔄 vterm repo present but not built — running doom sync to populate build dir..."
  "$DOOM_BIN/doom" sync
fi

if [ -d "$VTERM_BUILD_DIR" ]; then
  if [ -f "$VTERM_BUILD_DIR/vterm-module.so" ]; then
    echo "✅ vterm module already built"
  else
    echo "🛠️ Building vterm native module..."
    vterm_build_ok=0
    if verify_macos_compiler; then
      (
        export_macos_build_env
        cd "$VTERM_BUILD_DIR"
        if [ -f CMakeCache.txt ]; then
          cmake --build . --clean-first
        else
          cmake .
          make
        fi
      ) && vterm_build_ok=1
    fi

    if [ "$vterm_build_ok" -eq 1 ]; then
      echo "✅ vterm module built successfully"
    else
      echo "❌ vterm module build failed"
      echo "   If you saw 'stdlib.h: file not found', install Xcode CLT: xcode-select --install"
      note_shell_init_for_builds
      echo "   Then re-run bootstrap or build manually:"
      echo "     cd \"$VTERM_BUILD_DIR\" && cmake --build . --clean-first"
    fi
  fi
elif [ -d "$VTERM_REPO_DIR" ]; then
  echo "⚠️  vterm build dir still not found after sync — re-run bootstrap once more"
else
  echo "ℹ️  vterm not configured in Doom — skipping build"
fi

#################################
# Configure support for pdf tools
#################################
EPDFINFO_BIN="${DOOM_DIR}/.local/straight/build-${EMACS_VER}/pdf-tools/epdfinfo"
PDF_TOOLS_AUTOBUILD="${DOOM_DIR}/.local/straight/repos/pdf-tools/server/autobuild"
if [ ! -f "$EPDFINFO_BIN" ]; then
  echo "🛠️ Building epdfinfo server (pdf-tools autobuild)..."
  epdfinfo_build_ok=0
  if verify_macos_compiler; then
    (
      export_macos_build_env
      sh "$PDF_TOOLS_AUTOBUILD" -i "$(dirname "$EPDFINFO_BIN")" -D
    ) && epdfinfo_build_ok=1
  fi
  if [ "$epdfinfo_build_ok" -eq 1 ] && [ -f "$EPDFINFO_BIN" ]; then
    echo "✅ epdfinfo built successfully"
  else
    echo "❌ epdfinfo build failed — see output above"
    note_shell_init_for_builds
  fi
else
  echo "✅ epdfinfo already built"
fi

#################################
# Install chemacs2
#################################
CHEMACS2_PROFILES_FILE="$HOME/.emacs-profiles.el"
CHEMACS2_DIR="$HOME/.config/emacs"

write_chemacs2_profiles() {
  cat >"$CHEMACS2_PROFILES_FILE" <<'EOF'
(("default" .  ((user-emacs-directory . "~/.config/emacs/doom-emacs")))
 ("scratch" . ((user-emacs-directory . "~/.config/scratch-emacs"))))
EOF
}

is_chemacs2_init() {
  [ -f "$CHEMACS2_DIR/init.el" ] && grep -Fqs "chemacs" "$CHEMACS2_DIR/init.el"
}

install_chemacs2_files() {
  mkdir -p "$CHEMACS2_DIR"
  if [ -z "$(ls -A "$CHEMACS2_DIR" 2>/dev/null)" ]; then
    git clone https://github.com/plexus/chemacs2.git "$CHEMACS2_DIR"
    return
  fi

  local tmp
  tmp="$(mktemp -d)"
  git clone --depth 1 https://github.com/plexus/chemacs2.git "$tmp/chemacs2"
  local f
  for f in init.el early-init.el chemacs.el; do
    if [ ! -f "$CHEMACS2_DIR/$f" ]; then
      cp "$tmp/chemacs2/$f" "$CHEMACS2_DIR/$f"
    elif ! grep -Fqs "chemacs" "$CHEMACS2_DIR/$f"; then
      echo "⚠️  $CHEMACS2_DIR/$f exists and is not chemacs2; leaving it in place."
    fi
  done
  rm -rf "$tmp"
}

if is_chemacs2_init || [ -d "$CHEMACS2_DIR/.git" ]; then
  echo "✅ chemacs2 already present at $CHEMACS2_DIR"
else
  echo "🦬 λ Installing chemacs2 with Doom Emacs as default"
  install_chemacs2_files
fi

if [ ! -f "$CHEMACS2_PROFILES_FILE" ]; then
  write_chemacs2_profiles
  echo "✅ Wrote $CHEMACS2_PROFILES_FILE"
elif grep -Fqs '"~/.config/doom-emacs"' "$CHEMACS2_PROFILES_FILE"; then
  sed -i '' 's#"~/.config/doom-emacs"#"~/.config/emacs/doom-emacs"#' "$CHEMACS2_PROFILES_FILE"
  echo "✅ Pointed chemacs2 profiles at $DOOM_DIR"
else
  echo "✅ chemacs2 profiles already configured"
fi

# ~/.emacs.d (or ~/.emacs) wins over ~/.config/emacs, so chemacs2 would never run.
if [ -e "$HOME/.emacs.d" ] || [ -L "$HOME/.emacs.d" ] || [ -e "$HOME/.emacs" ]; then
  echo "⚠️  ~/.emacs.d or ~/.emacs exists: Emacs will skip chemacs2 in $CHEMACS2_DIR."
  echo "   Remove it to use the chemacs2 profiles in $CHEMACS2_PROFILES_FILE."
fi

#################################
# Install JetBrainsMono Nerd Font (manual fallback)
#################################
echo "🔤 Ensuring JetBrainsMono Nerd Font..."

FONT_DEST_DIR="$HOME/Library/Fonts"
if ls "$FONT_DEST_DIR"/JetBrainsMono*NerdFont*.ttf >/dev/null 2>&1; then
  echo "✅ JetBrainsMono Nerd Font already installed"
else
  TMP_DIR="$(mktemp -d)"
  echo "⬇️  Downloading JetBrainsMono Nerd Font..."
  curl -L -o "$TMP_DIR/font.zip" \
    https://github.com/ryanoasis/nerd-fonts/releases/latest/download/JetBrainsMono.zip

  unzip -q "$TMP_DIR/font.zip" -d "$TMP_DIR/fonts"
  mkdir -p "$FONT_DEST_DIR"
  cp "$TMP_DIR/fonts"/*.ttf "$FONT_DEST_DIR"
  rm -rf "$TMP_DIR"

  echo "✅ JetBrainsMono Nerd Font installed"
fi

#################################
# Optional language runtimes
#################################
if [ -t 0 ]; then
  read -rp "🌐 Install common language servers (node, python tools)? [y/N] " answer
else
  answer="n"
fi
if [[ "$answer" =~ ^[Yy]$ ]]; then
  echo "📡 Installing LSP helpers..."

  #################################
  # Node-based language servers
  #################################
  npm install -g \
    pyright \
    typescript \
    typescript-language-server \
    bash-language-server

  #################################
  # Python tooling via pipx
  #################################
  if ! command -v pipx >/dev/null 2>&1; then
    echo "🐍 Installing pipx..."
    brew install pipx
    pipx ensurepath
  fi

  export PATH="$HOME/.local/bin:$PATH"

  install_pipx_tool() {
    local tool="$1"

    if pipx list 2>/dev/null | grep -q "$tool"; then
      echo "✅ $tool already installed"
    else
      echo "📦 Installing $tool via pipx..."
      pipx install "$tool" || {
        echo "⚠️  Failed installing $tool with pipx"
      }
    fi
  }

  install_pipx_tool black
  install_pipx_tool isort
  install_pipx_tool flake8
  install_pipx_tool grip
fi

#################################
# Install mise
#################################
# One copy: Homebrew on Darwin (already on PATH via ~/.zshenv). Fall back to
# mise.run (~/.local/bin) when brew is unavailable. Do not curl-install on top
# of a brew formula — login shells used to pin that older binary via .zprofile.
if command -v brew >/dev/null 2>&1 && brew list mise &>/dev/null; then
  echo "✅ mise already installed via Homebrew"
elif command -v brew >/dev/null 2>&1; then
  echo "🛠️ Installing mise via Homebrew..."
  brew install mise
elif command -v mise >/dev/null 2>&1 || [[ -x "$HOME/.local/bin/mise" ]]; then
  echo "✅ mise already installed"
else
  echo "🛠️ Installing mise via mise.run..."
  curl -fsSL https://mise.run | sh
fi
if ! grep -Fqs "MISE_TRUSTED_CONFIG_PATHS" "$ZSHENV" 2>/dev/null; then
  echo 'export MISE_TRUSTED_CONFIG_PATHS="${HOME}/dev:${HOME}/Projects"' >>"$ZSHENV"
fi
ensure_mise_in_shell

#################################
# Install xteams
#################################
TEAMS_PATH=$(mdfind "kMDItemCFBundleIdentifier == 'com.microsoft.teams2' || kMDItemCFBundleIdentifier == 'com.microsoft.teams'" | head -n 1)
if [ -n "$TEAMS_PATH" ]; then
  echo "✅ Microsoft Teams is installed at: $TEAMS_PATH"
  if ! command -v xtreams >/dev/null 2>&1; then
    echo "  Installing xteams ..."
    mise use -g github:boazy/xteams-cli
  fi
else
  echo "❌ Microsoft Teams not detected, so not installing xteams-cli."
fi

#################################
# Install goimports
#################################
if ! command -v goimports >/dev/null 2>&1; then
  echo "🐹 Installing goimports ..."
  if ! command -v go >/dev/null 2>&1; then
    echo "🐹 Go toolchain not found — installing globally via mise..."
    mise use -g go@latest
  fi
  # mise's shell hook can't activate tools mid-script, so fall back to
  # `mise exec` when go isn't on PATH in this shell context. Note mise sets
  # GOBIN to the toolchain's bin dir, so goimports lands on PATH automatically
  # in shells where the go tool is active — no ~/go/bin PATH hacks needed.
  if command -v go >/dev/null 2>&1; then
    go install golang.org/x/tools/cmd/goimports@latest
  else
    mise exec go@latest -- go install golang.org/x/tools/cmd/goimports@latest
  fi
else
  echo "🐹 goimports is already installed"
fi

#################################
# Rust configuration
#################################
if ! grep -Fqs "CARGO_NET_GIT_FETCH_WITH_CLI" "$ZSH_BOOTSTRAP" 2>/dev/null; then
  echo 'export CARGO_NET_GIT_FETCH_WITH_CLI=true' >>"$ZSH_BOOTSTRAP"
fi

# rust-analyzer via rustup (never Homebrew — brew is ahead of ~/.cargo/bin).
# --ensure is idempotent: installs rustup if needed, then rust-analyzer + rust-src
# on every installed toolchain. Interactive cargo tools stay in setup_rust.sh.
echo "🦀 Ensuring rustup rust-analyzer..."
"$HOME/.config/todd/zsh/setup_rust.sh" --ensure

#################################
# oh-my-pi (omp) configuration
#   Config root: ~/.config/omp   State: ~/.local/share/omp, ~/.local/state/omp
#   Cache: ~/.cache/omp          ~/.omp is no longer used or created
#################################
ensure_omp_layout

#################################
# Install Krew if missing
#################################
if ! command -v kubectl-krew >/dev/null 2>&1; then
  echo "☸️ Installing Krew..."
  export KREW_ROOT="$HOME/.krew"
  (
    set -x
    cd "$(mktemp -d)" &&
      OS="$(uname | tr '[:upper:]' '[:lower:]')" &&
      ARCH="$(uname -m | sed -e 's/x86_64/amd64/' -e 's/\(arm\)\(64\)\?.*/\1\2/' -e 's/aarch64$/arm64/')" &&
      KREW="krew-${OS}_${ARCH}" &&
      curl -fsSLO "https://github.com/kubernetes-sigs/krew/releases/latest/download/${KREW}.tar.gz" &&
      tar zxvf "${KREW}.tar.gz"
    ./"${KREW}" install krew
  )
  echo "export KREW_ROOT=$HOME/.krew" >>"$ZSHENV"
  echo "path+=\"${KREW_ROOT}/bin\"" >>"$ZSHENV"
fi

#################################
# Docker configuration for Colima
#################################
echo "🐳 Configuring Docker..."

if ! grep -Fq 'DOCKER_CONTEXT' "$ZSH_BOOTSTRAP" 2>/dev/null; then
  echo 'export DOCKER_CONTEXT=colima' >>"$ZSH_BOOTSTRAP"
fi

if [ ! -f ~/.docker/config.json ]; then
  mkdir -p ~/.docker
  echo "{}" >~/.docker/config.json
fi

NEW_PATH="$BREW_PREFIX/lib/docker/cli-plugins"

tmp_config=$(mktemp)
trap 'rm -f "$tmp_config"' EXIT

if jq --arg path "$NEW_PATH" '
  .cliPluginsExtraDirs |= (. // []) |
  if (.cliPluginsExtraDirs | index($path) == null)
  then .cliPluginsExtraDirs += [$path]
  else .
  end
' ~/.docker/config.json >"$tmp_config"; then
  mv "$tmp_config" ~/.docker/config.json
  echo "✅ Docker config updated/verified."
else
  echo "❌ Failed to update Docker config."
fi

#################################
# Keep Spotlight out of build churn (macOS)
#################################
# A .metadata_never_index file in a directory tells Spotlight/mds never to
# index that tree. These roots hold only caches, VM disks, or toolchain and
# module downloads — nothing anyone finds via Spotlight search — but they
# churn constantly (Colima, Bazel, Cargo, Go builds), which keeps fseventsd
# and mds_stores pegged. Excluding them cuts indexer load without hiding
# anything worth searching. Absent dirs are skipped, so this is a no-op for
# tools a machine does not have. Company-specific repos are deliberately not
# listed here; their markers are placed per machine.
echo "🔍 Excluding build churn from Spotlight (.metadata_never_index) ..."

ensure_spotlight_never_index() {
  [[ "$(uname -s)" == Darwin ]] || return 0

  local dir marker root
  local dirs=(
    "$HOME/.cache"                             # XDG cache: Bazel, uv, pip, Homebrew
    "$HOME/Library/Caches"                     # macOS app caches
    "$HOME/.colima"                            # Colima VM disk + sockets
    "$HOME/.orbstack"                          # OrbStack VM state
    "$HOME/.docker"                            # Docker contexts/plugins
    "$HOME/.cargo/registry" "$HOME/.cargo/git" # crate sources/cache
    "$HOME/.rustup"                            # Rust toolchains
    "$HOME/go/pkg/mod"                         # Go module cache
    "$HOME/.npm"                               # npm cache/logs
    "$HOME/.bun/install/cache"                 # Bun cache
    "$HOME/.local/share/mise/installs"         # mise tool installs
    "$HOME/.gradle/caches" "$HOME/.m2/repository"
    "$HOME/.nuget/packages" # Java/.NET dependency caches
    "$HOME/Library/Developer/Xcode/DerivedData"
    "$HOME/Library/Developer/CoreSimulator" # Xcode build outputs/devices
  )
  for dir in "${dirs[@]}"; do
    [ -d "$dir" ] || continue
    marker="$dir/.metadata_never_index"
    if [ ! -e "$marker" ]; then
      touch "$marker"
      echo "  .metadata_never_index: ${dir#"$HOME"/}"
    fi
  done

  # Per-clone build outputs (Rust target/, JS node_modules/, ...) under the
  # usual clone roots. Names only — no company-specific paths — so a machine
  # picks up whatever checkouts exist by the time bootstrap runs.
  for root in "$HOME/dev" "$HOME/Projects"; do
    [ -d "$root" ] || continue
    while IFS= read -r -d '' dir; do
      marker="$dir/.metadata_never_index"
      if [ ! -e "$marker" ]; then
        touch "$marker"
        echo "  .metadata_never_index: ${dir#"$HOME"/}"
      fi
    done < <(find "$root" -name .git -prune -o -type d \
      \( -name target -o -name node_modules -o -name .next \
      -o -name .turbo -o -name .parcel-cache \) -prune -print0 2>/dev/null)
  done
}
ensure_spotlight_never_index

#################################
# Configure Boost / native build env
#################################
echo "🚀 Checking Boost cpp library configuration ..."
ensure_macos_build_env_in_shell

#################################
# Configure optional LLM and give hint if not enabled
#################################
if [ -z "${LLM_PROVIDERS:-}" ]; then
  echo "🤖 AI with local LLMs is not enabled. Set LLM_PROVIDERS to 'ollama' (only one supported now) and re-run to enable it..."
else
  if [[ "$LLM_PROVIDERS" == "ollama" ]] && ! command -v "$LLM_PROVIDERS" >/dev/null 2>&1; then
    echo "🦙 Installing Ollama ..."
    curl -fsSL https://ollama.com/install.sh | sh
    echo "🦙 Pulling some language models ..."
    ollama pull llama3
    ollama pull qwen3.6
  fi
  echo "🦙 Verifying Ollama network exposure..."
  ifconfig | grep 192 | cut -d ' ' -f 2 | sed -e 's#^#curl -s http://#' -e s'#$#:11434#' | bash
  echo ""
fi

#################################
# Final message
#################################
echo "🎉 Bootstrap complete!"
echo "➡ Restart your shell, then for emacs verification run:"
echo "   which emacs"
echo "   emacs --version"
echo "   (native-comp-available-p) ;; M-: inside emacs"
