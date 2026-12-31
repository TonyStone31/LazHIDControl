# LazHIDControl next to other tools

[Back to the README](README.md)

This is what each tool's own documentation said as of October 2026. If I got
something wrong, [open an issue](https://github.com/TonyStone31/LazHIDControl/issues).

| | Runs on | Wayland | Other programs' windows | Global hotkeys | Screenshots | Types any Unicode text | The user installs |
|---|---|---|---|---|---|---|---|
| **LazHIDControl / hidctl** | Linux, Windows, macOS | typing, mouse, screenshots, recording keys (tested on KDE) | X11, Windows, macOS | X11, Windows, macOS (components, not hidctl) | yes | yes, on any layout; [Wayland has limits](WAYLAND.md#keyboard-and-mouse) | nothing: one binary, or built into your program |
| xdotool | Linux and BSD, X11 | no | yes | no | no | yes | the xdotool package |
| ydotool | Linux | typing, mouse | no | no | no | no, US layout key codes | a daemon with access to `/dev/uinput` |
| AutoHotkey | Windows | - | yes | yes | finds pixels and pictures; no saving | yes | AutoHotkey, or a compiled script |
| AutoIt | Windows | - | yes | yes | yes | yes | AutoIt, or a compiled script |
| PyAutoGUI | Windows, macOS, Linux X11 | no | Windows only | no | yes, and finds pictures | no, keys it can name | Python and its packages |

## Where the others are ahead

- **Reading controls.** AutoIt, AutoHotkey and pywinauto can find a Windows
  button by its name or read the text in an edit box. hidctl clicks positions
  and cannot read a control. That would take each system's accessibility
  interface (UI Automation, macOS Accessibility, AT-SPI), and it is not built.
- **Finding pictures on the screen.** SikuliX, PyAutoGUI and AutoHotkey can
  find a picture and click it. hidctl only takes pictures.
- **Waiting for a control.** Browser tools such as Playwright wait until a
  button is ready. hidctl can wait for a window to appear, or for a fixed time.
- **A real language.** AutoHotkey has variables, loops and functions. A hidctl
  script is a list of commands. For loops, generate it from a shell script or
  write a Pascal program.
- **A recorder.** `THIDInputMonitor` reports the keys and clicks, but there is
  no program yet that turns them into a script.

## Limits every tool has

- **Wayland** does not tell a program where windows are. Hotkeys go through a
  portal that only serves installed applications, and watching the keyboard
  takes a rule from the administrator.
- **macOS** makes the user allow each program before it can type, click, watch
  keys or read the screen.
- **Windows** blocks input to a program running as administrator unless the
  sender is running as administrator too.
