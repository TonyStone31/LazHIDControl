# hidctl

[Back to the README](../README.md)

Control the mouse, the keyboard and other programs' windows from a shell, on
Linux, Windows and macOS. It is one program, and it does not need xdotool,
wmctrl or ImageMagick.

```sh
lazbuild --add-package-link lazhidcontrol/lazhidcontrol.lpk
lazbuild hidctl/hidctl.lpi
./hidctl/hidctl --help   # every command
```

The examples below assume you put `hidctl` on your `PATH`.

## On the command line

It uses xdotool's names, and you can put several commands on one line:

```sh
hidctl search --name "Text Editor" windowactivate key ctrl+a type "Hello" key Return
hidctl getactivewindow getwindowgeometry
hidctl mousemove 400 300 click 1 sleep 0.5 type --delay 20 "typed slowly"
```

These are the xdotool commands it has:

| | |
|---|---|
| Windows | `search` (`--name`, `--class`, `--pid`), `getactivewindow`, `getwindowfocus`, `getwindowname`, `getwindowpid`, `getwindowgeometry`, `windowactivate`, `windowfocus`, `windowraise`, `windowmove`, `windowsize`, `windowminimize`, `windowclose`, `windowmap`, `windowunmap` |
| Mouse | `mousemove`, `mousemove_relative`, `click` (`--repeat`), `mousedown`, `mouseup`, `getmouselocation` |
| Keyboard | `key`, `keydown`, `keyup`, `type` (`--delay`) |
| Other | `sleep`, `getdisplaygeometry`, `get_num_desktops`, `get_desktop`, `set_desktop` |

Two differences to know about: `search` takes plain text, not a regular
expression, and `--clearmodifiers`, `--sync` and `--onlyvisible` are accepted but
ignored. `--window <title>` only works at the very start, before the first
command or the script. After a command it is ignored.

## Scripts

A script is a text file with one command on each line:

```
# save as hello.txt
waitfor 5000 Text Editor
activate
at 200 150
click
type Hello from a script
shot hello.png
```

```sh
hidctl hello.txt
hidctl --window "Text Editor" -      # reads commands from standard input
```

Coordinates count from the inside corner of the window, below the title bar, so
a script still works when the window opens somewhere else. The script stops at
the first command that fails, and hidctl exits with a non-zero code.

There are no variables or loops. Let the shell do that part and pipe the result
in. This draws a wave with the button held down:

```bash
{
  echo "dwell 8"
  echo "at 300 400"
  echo "press"
  awk 'BEGIN { for (i = 0; i < 140; i++)
                 printf "at %d %d\n", 300 + i*6, 400 + int(90*sin(i/12)) }'
  echo "release"
  echo "shot wave.png"
} | hidctl --window "Some App" -
```

## Script commands

The xdotool commands work in a script too. Blank lines and lines starting with
`#` are skipped.

| Window | |
|---|---|
| `find <text>` | use the window whose title contains this |
| `waitfor <ms> <text>` | the same, but keep looking that long |
| `activate` | bring it to the front |
| `geometry x y w h` | move and resize it |
| `minimize`, `restore` | |
| `title` | print its title |

| Mouse | |
|---|---|
| `at x y` | move the pointer there |
| `at x y <ms>` | take that long to get there; good for recordings and tooltips |
| `click [l\|r\|m]`, `dblclick [l\|r\|m]` | left button unless you say otherwise |
| `press [l\|r\|m]`, `release [l\|r\|m]` | hold a button down, let it go |
| `drag x1 y1 x2 y2 [l\|r\|m] [ms]` | |
| `scroll up\|down [n]` | |
| `dwell <ms>` | how long to rest after each `at` (120) |
| `scale lcl` | read coordinates as the `Left` and `Top` in a Lazarus form, and grow them with the screen's scaling. `scale 125` sets the percentage, `scale off` goes back to pixels |

| Keyboard | |
|---|---|
| `type <text>` | any Unicode text, on any keyboard layout; [Wayland has limits](../WAYLAND.md#keyboard-and-mouse) |
| `type --human <text>` | the same, with uneven pauses like a person |
| `key <name>` | a key or a combination: `return`, `f5`, `ctrl+shift+t`. `hidctl --help` lists the names |
| `hold <name>`, `let <name>` | hold a key down, let it go |

`super`, `cmd` and `win` are the same key: Command on a Mac, the Windows key on
Windows, Super on Linux.

| Pictures | |
|---|---|
| `shot <file.png>` | the window, with its title bar. It fails if no window has been found yet |
| `shotarea x y w h <file.png>` | part of the window |
| `shotdesk <file.png>` | the whole desktop |

| Other | |
|---|---|
| `wait <ms>` | |
| `echo <text>` | print a line |
| `clipget`, `clipset <text>` | read or set the clipboard. On Linux the text you set is gone when hidctl ends, unless a clipboard manager keeps it |
| `idle` | print the idle time in milliseconds |
| `power` | print the power source, battery and charging |
| `permissions` | print whether typing and watching are allowed |
| `grant` | ask for both permissions |
| `revoke` | remove the udev rules on Wayland; open the Input Monitoring settings on macOS. A running program may keep its access until it exits |

**`grant` on Wayland is a big one.** It lets every program you run send input and
read the keyboard, passwords included. [WAYLAND.md](../WAYLAND.md#the-udev-rules)
has the details.

## One script for every system

[check.hid](../tests/scriptcheck/check.hid) runs unchanged on Linux with X11,
Windows and macOS and gets the same result. If you want that from your own
script:

- Use `scale lcl` for a Lazarus program, so the numbers match the form on any
  screen.
- Choose list and menu items with the arrow keys. Their heights differ.
- Avoid shortcuts that differ. On a Mac, Ctrl+A goes to the start of the line,
  and most shortcuts use Command.
- Avoid the End key by itself in a Mac text field, because it does not move the
  caret. Click past the end of the text.
- Watch out for a main menu. On Linux it is inside the window, so coordinates
  count from the top of the menu bar.

This is handy for documentation too. Add a `shot` at each step, run the script
on each system, and you have a matching set of pictures.

On Wayland the window commands do not work, and neither does anything that
counts from a window. Typing, keys, `mousemove` and `shotdesk` do.

## Testing in a nested X server

This keeps a script away from your own mouse and keyboard:

```sh
Xephyr :9 -screen 1500x850 &
DISPLAY=:9 openbox &            # moving and resizing need a window manager
DISPLAY=:9 ./someapp &
DISPLAY=:9 hidctl --window "Some App" script.txt
```

## What it cannot do

It cannot read a button or a text box, so a script cannot check what the program
is showing. Take a picture and look at it, or have the program write down its
own result, as the script check does.

## From Pascal

hidctl is about 900 lines of Pascal on top of the package, and you can call the
same code yourself. On Linux you can even run it as a script with instantfpc:

```pascal
#!/usr/bin/env instantfpc
program drive;
{$mode objfpc}{$H+}
uses
  cthreads, Interfaces, Types, Forms, Controls,
  HIDMouseAndKeyInput, WindowManager, WindowManagerIntf;
var
  W: TWindowHandle;
  Inside: TRect;
begin
  Application.Initialize;
  EnsureWindowManager;
  W := WindowMgr.FindWindow('HID Script Check');
  WindowMgr.ActivateWindow(W);
  Inside := WindowMgr.GetClientRect(W);
  MouseInput.Move([], Inside.Left + 150, Inside.Top + 32);
  MouseInput.Click(mbLeft, []);
  KeyInput.PressString('typed by a Pascal script');
end.
```

instantfpc has to know where the compiled units are. For GTK2:

```sh
export INSTANTFPCOPTIONS="-Fu<lazarus>/lcl/units/x86_64-linux \
  -Fu<lazarus>/lcl/units/x86_64-linux/gtk2 \
  -Fu<lazarus>/components/lazutils/lib/x86_64-linux \
  -Fu<this package>/lazhidcontrol/lib/x86_64-linux/gtk2 -dLCL -dLCLgtk2"
```
