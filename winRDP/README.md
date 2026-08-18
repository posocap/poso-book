# winRDP

`winRDP` is a user-scoped launcher for connecting from Fedora to a Windows host over RDP with clipboard and file sharing enabled.

## Target assumptions

- Qubes OS Fedora 43 XFCE user environment
- No system-wide installation required
- App data remains in a visible user directory: `~/winRDP`

## Features

- One-time setup wizard (first install)
- Required setup fields:
  - Windows host/IP
  - Windows username
  - Authentication method (`keyring` or `prompt_each_time`)
  - Shared folder path
  - Display mode options
- Clipboard redirection (`/clipboard`)
- Shared folder mapping (`/drive:shared,<path>`)
- User start-menu integration via desktop entry

## Security approach for credentials

- Preferred: store password in user keyring (`secret-tool`) when `keyring` is selected.
- Fallback: if keyring is unavailable, password is not persisted and is requested at launch.

## Install (one-time wizard)

From this repository:

```bash
chmod +x /home/runner/work/poso-book/poso-book/winRDP/install.sh
/home/runner/work/poso-book/poso-book/winRDP/install.sh
```

The installer copies runtime files to `~/winRDP`, writes `~/winRDP/config.env`, and installs a user-scoped menu entry when `xdg-desktop-menu` is available.
All app-owned files stay in the visible `~/winRDP` directory.

## Launch

```bash
~/winRDP/winRDP.sh
```

## Uninstall

1. Remove start-menu entry (if installed):

```bash
xdg-desktop-menu uninstall --mode user ~/winRDP/winRDP.desktop
```

2. Remove user app files:

```bash
rm -rf ~/winRDP
```

3. Remove stored keyring secret manually if previously stored (`app=winRDP`, matching `host` and `user`).
