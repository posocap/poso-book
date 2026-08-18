#!/usr/bin/env bash
set -euo pipefail

APP_DIR="$HOME/winRDP"
CONFIG_FILE="$APP_DIR/config.env"
DESKTOP_FILE="$APP_DIR/winRDP.desktop"
RUN_SCRIPT="$APP_DIR/winRDP.sh"
INSTALL_SCRIPT="$APP_DIR/install.sh"

print_error() {
  printf 'Error: %s\n' "$1" >&2
}

require_cmd() {
  command -v "$1" >/dev/null 2>&1 || {
    print_error "Required command not found: $1"
    exit 1
  }
}

validate_host() {
  local value="$1"
  [[ -n "$value" ]] || return 1
  [[ "$value" =~ ^[a-zA-Z0-9._:-]+$ ]]
}

validate_username() {
  local value="$1"
  [[ -n "$value" ]]
}

validate_share_path() {
  local value="$1"
  [[ -d "$value" ]]
}

prompt_nonempty() {
  local prompt="$1"
  local value=""
  while true; do
    read -r -p "$prompt" value
    if [[ -n "$value" ]]; then
      printf '%s' "$value"
      return 0
    fi
    printf 'Value cannot be empty.\n'
  done
}

prompt_yes_no() {
  local prompt="$1"
  local answer=""
  while true; do
    read -r -p "$prompt [y/n]: " answer
    case "${answer,,}" in
      y|yes) printf 'yes'; return 0 ;;
      n|no) printf 'no'; return 0 ;;
      *) printf 'Please answer y or n.\n' ;;
    esac
  done
}

prompt_auth_method() {
  local answer=""
  while true; do
    printf 'Authentication method:\n'
    printf '  1) keyring (store password in user keyring if available)\n'
    printf '  2) prompt_each_time (never store password)\n'
    read -r -p 'Choose [1-2]: ' answer
    case "$answer" in
      1) printf 'keyring'; return 0 ;;
      2) printf 'prompt_each_time'; return 0 ;;
      *) printf 'Invalid choice.\n' ;;
    esac
  done
}

prompt_display_mode() {
  local answer=""
  while true; do
    printf 'Display mode:\n'
    printf '  1) fullscreen\n'
    printf '  2) windowed\n'
    read -r -p 'Choose [1-2]: ' answer
    case "$answer" in
      1) printf 'fullscreen'; return 0 ;;
      2) printf 'windowed'; return 0 ;;
      *) printf 'Invalid choice.\n' ;;
    esac
  done
}

write_config() {
  local host="$1"
  local username="$2"
  local auth_method="$3"
  local share_path="$4"
  local display_mode="$5"
  local width="$6"
  local height="$7"
  local dynamic_resolution="$8"

  cat > "$CONFIG_FILE" <<CFG
CONFIG_VERSION=1
HOST=$(printf '%q' "$host")
USERNAME=$(printf '%q' "$username")
AUTH_METHOD=$(printf '%q' "$auth_method")
SHARE_PATH=$(printf '%q' "$share_path")
DISPLAY_MODE=$(printf '%q' "$display_mode")
WIDTH=$(printf '%q' "$width")
HEIGHT=$(printf '%q' "$height")
DYNAMIC_RESOLUTION=$(printf '%q' "$dynamic_resolution")
CFG
}

store_password_keyring() {
  local host="$1"
  local username="$2"

  if ! command -v secret-tool >/dev/null 2>&1; then
    printf 'secret-tool not found. Password will be prompted at launch.\n'
    return 0
  fi

  local password=""
  while true; do
    read -r -s -p "Enter Windows password for $username@$host: " password
    printf '\n'
    [[ -n "$password" ]] && break
    printf 'Password cannot be empty.\n'
  done

  printf '%s' "$password" | secret-tool store --label='winRDP Windows RDP Password' app winRDP host "$host" user "$username"
  printf 'Password stored in user keyring.\n'
}

install_runtime_files() {
  mkdir -p "$APP_DIR"

  cp "$(dirname "$0")/winRDP.sh" "$RUN_SCRIPT"
  cp "$(dirname "$0")/install.sh" "$INSTALL_SCRIPT"
  chmod +x "$RUN_SCRIPT"
  chmod +x "$INSTALL_SCRIPT"

  cat > "$DESKTOP_FILE" <<DESKTOP
[Desktop Entry]
Version=1.0
Type=Application
Name=winRDP
Comment=Connect to Windows over RDP
Exec=$RUN_SCRIPT
Terminal=true
Categories=Network;RemoteAccess;
StartupNotify=true
DESKTOP
}

install_start_menu_entry() {
  if command -v xdg-desktop-menu >/dev/null 2>&1; then
    xdg-desktop-menu install --mode user "$DESKTOP_FILE" || printf 'Could not install start menu entry automatically.\n'
  else
    printf 'xdg-desktop-menu not found; desktop file remains at %s\n' "$DESKTOP_FILE"
  fi
}

main() {
  require_cmd mkdir

  mkdir -p "$APP_DIR"
  install_runtime_files

  printf 'winRDP one-time setup\n'
  printf 'Target environment: Qubes OS Fedora 43 XFCE user session\n\n'

  local host username auth_method share_path display_mode width="" height="" dynamic_resolution

  while true; do
    host=$(prompt_nonempty 'Windows host or IP: ')
    validate_host "$host" && break
    printf 'Invalid host/IP format.\n'
  done

  while true; do
    username=$(prompt_nonempty 'Windows username: ')
    validate_username "$username" && break
    printf 'Invalid username.\n'
  done

  auth_method=$(prompt_auth_method)

  while true; do
    share_path=$(prompt_nonempty 'Folder to share with Windows (absolute path): ')
    validate_share_path "$share_path" && break
    printf 'Shared folder path must exist.\n'
  done

  display_mode=$(prompt_display_mode)
  dynamic_resolution=$(prompt_yes_no 'Enable dynamic resolution')

  if [[ "$display_mode" == "windowed" ]]; then
    while true; do
      width=$(prompt_nonempty 'Window width (e.g., 1280): ')
      [[ "$width" =~ ^[0-9]+$ ]] && break
      printf 'Width must be numeric.\n'
    done
    while true; do
      height=$(prompt_nonempty 'Window height (e.g., 800): ')
      [[ "$height" =~ ^[0-9]+$ ]] && break
      printf 'Height must be numeric.\n'
    done
  fi

  write_config "$host" "$username" "$auth_method" "$share_path" "$display_mode" "$width" "$height" "$dynamic_resolution"

  if [[ "$auth_method" == "keyring" ]]; then
    store_password_keyring "$host" "$username"
  fi

  install_start_menu_entry

  printf '\nSetup complete. Files are stored in: %s\n' "$APP_DIR"
  printf 'Launch with: %s\n' "$RUN_SCRIPT"
}

main "$@"
