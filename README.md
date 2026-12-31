# LazHIDControl

Lazarus components that type, click, take screenshots and control other
programs' windows, on Linux, Windows and macOS. Drop one on a form, set a few
properties and write an event handler.

There is also [hidctl](hidctl/README.md), a command-line tool that does the
same things from a script. It accepts many of xdotool's commands.

![The demo listing the windows on a Mac](images/macos/demo-windows.png)

## Try it

Here is a hotkey that types today's date into whatever program you are using.
Put a `THIDHotkey` and a `THIDKeyboard` on a form, set the hotkey's `ShortCut`
to Ctrl+Alt+D and `Enabled` to True, then:

```pascal
procedure TForm1.HIDHotkey1Hotkey(Sender: TObject);
begin
  HIDKeyboard1.TypeText(FormatDateTime('yyyy-mm-dd', Date));
end;
```

The [demo](examples/automation/) has a tab for everything else.

## Install

1. Open `lazhidcontrol/lazhidcontrol.lpk` in Lazarus.
2. Click **Compile**, then **Use → Install**, and let Lazarus rebuild itself.

It only needs the LCL and FCL that come with Lazarus. On Linux it also links to
the X11, Xtst and D-Bus libraries. Desktops already have those, but you may need
their `-dev` packages to compile.

## The components

| | Component | What it does |
|---|---|---|
| <img src="lazhidcontrol/design/resources/THIDKeyboard_200.png" width="32" height="32" alt=""> | `THIDKeyboard` | Types text and presses keys |
| <img src="lazhidcontrol/design/resources/THIDMouse_200.png" width="32" height="32" alt=""> | `THIDMouse` | Moves, clicks, drags and scrolls |
| <img src="lazhidcontrol/design/resources/THIDHotkey_200.png" width="32" height="32" alt=""> | `THIDHotkey` | Runs your code on a key combination, from any program |
| <img src="lazhidcontrol/design/resources/THIDWindow_200.png" width="32" height="32" alt=""> | `THIDWindow` | Finds, activates, moves and resizes windows |
| <img src="lazhidcontrol/design/resources/THIDScreenshot_200.png" width="32" height="32" alt=""> | `THIDScreenshot` | Captures the desktop, a monitor, a window or an area |
| <img src="lazhidcontrol/design/resources/THIDInputMonitor_200.png" width="32" height="32" alt=""> | `THIDInputMonitor` | Records keys and clicks, so a task can be played back |
| <img src="lazhidcontrol/design/resources/THIDClipboardMonitor_200.png" width="32" height="32" alt=""> | `THIDClipboardMonitor` | Tells you when the clipboard changes |
| <img src="lazhidcontrol/design/resources/THIDSystemIdle_200.png" width="32" height="32" alt=""> | `THIDSystemIdle` | Tells you when the mouse and keyboard go idle, and when they are used again |
| <img src="lazhidcontrol/design/resources/THIDPowerMonitor_200.png" width="32" height="32" alt=""> | `THIDPowerMonitor` | Reports sleep, wake, battery and charging |
| <img src="lazhidcontrol/design/resources/THIDPermission_200.png" width="32" height="32" alt=""> | `THIDPermission` | Asks the user for permission on macOS and Wayland |

[The manual](MANUAL.md) has the details on each one.

## What works

| | Linux, X11 | Windows | macOS | Linux, Wayland |
|---|:---:|:---:|:---:|:---:|
| Type text, Unicode included | ✅ | ✅ | ✅ | ✅ |
| Press keys and combinations | ✅ | ✅ | ✅ | ✅ |
| Move, click and scroll | ✅ | ✅ | ✅ | ✅ screen coordinates only |
| Global hotkeys | ✅ | ✅ | ✅ | ❌ not written yet |
| Control other programs' windows | ✅ | ✅ | ✅ | ❌ |
| Screenshots | ✅ | ✅ | ✅ | ✅ but not of one window |
| Record keys for playback | ✅ | ✅ | ✅ | ✅ |
| Record clicks for playback | ✅ | ✅ | ✅ | ❌ |
| Clipboard changes | ✅ | ✅ | ✅ | ✅ |
| Idle time | ✅ | ✅ | ✅ | ✅ |
| Power and battery status | ✅ | ✅ | ✅ | ✅ |
| Sleep and wake events | ✅ | not tried | not tried | not tried |

I tested on Linux Mint, Windows 10, macOS 15 on Intel, and KDE Plasma 6 for
Wayland. GTK2, GTK3 and Qt5 work on X11. I have not tried Qt6, GNOME on Wayland
or an Apple Silicon Mac, so [reports are welcome](https://github.com/TonyStone31/LazHIDControl/issues).
[TESTED.md](TESTED.md) has the versions and the known problems.

**macOS and Wayland ask the user first.** On a Mac, your program has to be
allowed under System Settings > Privacy & Security. On Wayland, the desktop
asks before a program can type or click. `THIDPermission` handles both; see
[the manual](MANUAL.md#thidpermission) and [WAYLAND.md](WAYLAND.md).

## hidctl

```sh
lazbuild --add-package-link lazhidcontrol/lazhidcontrol.lpk
lazbuild hidctl/hidctl.lpi
./hidctl/hidctl search --name "Text Editor" windowactivate key ctrl+a type "Hello"
```

I use it to test the windows of my other projects. The same script can drive
the same program on all three systems. Here is one script after a run on each:

| Linux, GTK3 | Windows 10 | macOS 15 |
|---|---|---|
| ![](images/same-script/linux-gtk3.png) | ![](images/same-script/windows.png) | ![](images/same-script/macos.png) |

[hidctl/README.md](hidctl/README.md) has the commands and how to write a script
like that one.

## More to read

- [MANUAL.md](MANUAL.md): every component, and using the units without a form
- [hidctl/README.md](hidctl/README.md): the command-line tool
- [WAYLAND.md](WAYLAND.md): what Wayland allows and how the package deals with it
- [TESTED.md](TESTED.md): what was tested, and on what
- [COMPARISON.md](COMPARISON.md): xdotool, AutoHotkey and others next to this
- [TODO.md](TODO.md): what still needs doing

## Credits

This started from LazMouseAndKeyInput, which Tom Gregorovic wrote in 2008 and
which ships with Lazarus. Sammarco Francesco wrote its Cocoa units. The hotkeys
were adapted from the Codebot library by Anthony Walter. I learned a lot about
sending input from their code.

That code was under the GPL, and I wanted a package anyone could use in any
program. So in October 2026 the keyboard, mouse and hotkey units were written
new from a written description, by a writer who had not seen the earlier code.
The rest is by Tony Stone.

## License

[0BSD](LICENSE). Use it in anything, open or closed, with or without credit.
Releases before October 2026 were GPL-2.0-or-later, and copies of those stay
that way.
