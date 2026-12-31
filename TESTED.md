# What was tested

[Back to the README](README.md)

## Systems

| | Tested on |
|---|---|
| Linux, X11 | Linux Mint, in a nested X server: GTK2 and GTK3 with Lazarus and FPC trunk, GTK2 with Lazarus 4.8 and FPC 3.2.4 |
| Linux, X11, Qt5 | Ubuntu 26.04 with its own Lazarus 4.4 and FPC 3.2.2 |
| Windows | Windows 10, in a virtual machine |
| macOS | macOS 15 on Intel, in a virtual machine, with Lazarus 4.8 and FPC 3.2.4 |
| Linux, Wayland | KDE Plasma 6 on Ubuntu 26.04, in a virtual machine, GTK3 |

**Not tried:** Qt6, GNOME on Wayland, more than one screen on Wayland, and
Apple Silicon. Battery changes on a Mac need a real one, and so do its sleep
and wake events.

## Results

| | Linux, X11 | Windows | macOS | Linux, Wayland |
|---|---|---|---|---|
| Typing, Unicode included | ✅ US, German, French, Spanish and Russian layouts | ✅ | ✅ | ✅ |
| Keys with Ctrl, Alt, Shift | ✅ | ✅ | ✅ | ✅ |
| Move, click, scroll | ✅ | ✅ | ✅ | ✅ screen coordinates only |
| Back and forward mouse buttons | ✅ GTK2 and Qt5; not GTK3, see below | ✅ | did not get through the virtual machine | not tried; the code sends a left click instead |
| Global hotkeys | ✅ | ✅ | ✅ | ❌ not written |
| Find, activate, move, size and minimize windows | ✅ | ✅ | ✅ | ❌ not possible |
| Screenshots | ✅ | ✅ | ✅ | ✅ through the desktop's portal |
| Clipboard changes | ✅ | ✅ | ✅ | ✅ through XWayland |
| Idle time | ✅ | ✅ | ✅ | ✅ |
| Power status | ✅ | ✅ | ✅ | ✅ |
| Sleep and wake events | ✅ | not tried | not tried | not tried |
| Watching keys | ✅ | ✅ | ✅ | ✅ with the udev rule |
| Watching clicks | ✅ | ✅ | ✅ | ❌ not possible yet |
| hidctl | ✅ | ✅ | ✅ | ✅ except the window commands |
| One hidctl script, same result everywhere | ✅ GTK2 and GTK3; Qt5 all but the double-click | ✅ | ✅ | ❌ needs window positions |

## Known problems

- **GTK3 programs do not receive the back and forward mouse buttons.** The
  LCL's GTK3 widgetset drops them.
- **GTK3 with released Lazarus versions:** the package builds, but a few keys
  do not reach a GTK3 program made with them.
- **Qt5 can miss a double-click on a slow machine.** The LCL times the two
  presses when it processes them, not when they happened.

## The checks

The programs are in [tests](tests/):

| | What it does |
|---|---|
| `inputcheck` | types, clicks, drags and scrolls in its own window, then checks what it received (29 checks) |
| `hotkeycheck` | registers global hotkeys and presses them (23 checks) |
| `scriptcheck` | drives a small program with [one hidctl script](tests/scriptcheck/check.hid) and compares the result with [the expected lines](tests/scriptcheck/expected.txt) |
| `run_macos.sh` | the macOS checks |

They take over the keyboard and mouse, so run them in a nested X server or a
virtual machine. `scriptcheck/run.sh` starts its own nested X server on Linux;
use `run-windows.ps1` on Windows.

The keyboard, mouse and hotkey units were checked again on 15 October 2026,
after they were rewritten. Linux and Windows ran `inputcheck` and
`hotkeycheck`. macOS ran the hotkey check, and typing was tried in TextEdit.
On Wayland, hidctl typed and clicked in KWrite. The script check passed on 16
October 2026 on Linux (GTK2 and GTK3), Windows 10 and macOS 15.
