#!/usr/bin/env bash
set -euo pipefail

APP_DIR="$HOME/winRDP"
CONFIG_FILE="$APP_DIR/config.env"
INSTALL_SCRIPT="$APP_DIR/install.sh"

print_error() {
  printf 'Error: %s\n' "$1" >&2
}

detect_rdp_client() {
  if command -v xfreerdp >/dev/null 2>&1; then
    printf 'xfreerdp'
    return 0
  fi
  if command -v xfreerdp3 >/dev/null 2>&1; then
    printf 'xfreerdp3'
    return 0
  fi
  return 1
}

load_or_bootstrap_config() {
  if [[ ! -f "$CONFIG_FILE" ]]; then
    if [[ -x "$INSTALL_SCRIPT" ]]; then
      printf 'No configuration found. Starting one-time setup wizard.\n'
      "$INSTALL_SCRIPT"
    else
      print_error "Configuration not found at $CONFIG_FILE"
      print_error "Run /home/runner/work/poso-book/poso-book/winRDP/install.sh first."
      exit 1
    fi
  fi

  # shellcheck disable=SC1090
  source "$CONFIG_FILE"

  : "${HOST:?Missing HOST in config}"
  : "${USERNAME:?Missing USERNAME in config}"
  : "${AUTH_METHOD:?Missing AUTH_METHOD in config}"
  : "${SHARE_PATH:?Missing SHARE_PATH in config}"
  : "${DISPLAY_MODE:?Missing DISPLAY_MODE in config}"
  : "${DYNAMIC_RESOLUTION:?Missing DYNAMIC_RESOLUTION in config}"
}

get_password() {
  local pw=""

  case "$AUTH_METHOD" in
    keyring)
      if command -v secret-tool >/dev/null 2>&1; then
        pw="$(secret-tool lookup app winRDP host "$HOST" user "$USERNAME" || true)"
      fi
      if [[ -z "$pw" ]]; then
        read -r -s -p "Windows password for $USERNAME@$HOST: " pw
        printf '\n'
      fi
      ;;
    prompt_each_time)
      read -r -s -p "Windows password for $USERNAME@$HOST: " pw
      printf '\n'
      ;;
    *)
      print_error "Unsupported auth method: $AUTH_METHOD"
      exit 1
      ;;
  esac

  [[ -n "$pw" ]] || {
    print_error "Password cannot be empty."
    exit 1
  }

  printf '%s' "$pw"
}

main() {
  local rdp
  rdp="$(detect_rdp_client)" || {
    print_error "xfreerdp/xfreerdp3 is required but not found."
    exit 1
  }

  load_or_bootstrap_config

  [[ -d "$SHARE_PATH" ]] || {
    print_error "Shared folder does not exist: $SHARE_PATH"
    exit 1
  }

  local pw
  pw="$(get_password)"

  local args=()
  args+=("/v:$HOST")
  args+=("/u:$USERNAME")
  args+=("/p:$pw")
  args+=("/cert:tofu")
  args+=("/clipboard")
  args+=("/drive:shared,$SHARE_PATH")
  args+=("+auto-reconnect")

  if [[ "$DYNAMIC_RESOLUTION" == "yes" ]]; then
    args+=("/dynamic-resolution")
  fi

  if [[ "$DISPLAY_MODE" == "fullscreen" ]]; then
    args+=("/f")
  else
    if [[ -n "${WIDTH:-}" && -n "${HEIGHT:-}" ]]; then
      args+=("/size:${WIDTH}x${HEIGHT}")
    fi
  fi

  "$rdp" "${args[@]}"
}

main "$@"
