# The LazHIDControl manual

[Back to the README](README.md)

- [Before you start](#before-you-start)
- Doing things: [THIDKeyboard](#thidkeyboard), [THIDMouse](#thidmouse),
  [THIDWindow](#thidwindow), [THIDScreenshot](#thidscreenshot)
- Reacting to things: [THIDHotkey](#thidhotkey),
  [THIDInputMonitor](#thidinputmonitor),
  [THIDClipboardMonitor](#thidclipboardmonitor),
  [THIDSystemIdle](#thidsystemidle), [THIDPowerMonitor](#thidpowermonitor)
- [THIDPermission](#thidpermission)
- [Without a form](#without-a-form)
- [The demo](#the-demo)
- [System notes](#system-notes)

## Before you start

Input goes to the program that has the focus, or to wherever the pointer is.
Nothing picks a target for you, so activate the right window first.

A few things are the same for all the components:

- Nothing runs in the designer. The ones with an `Enabled` property start when
  the form loads, if you set it to True.
- Errors go to `OnError` and `LastError`, never to a dialog. `THIDKeyboard` and
  `THIDMouse` are different: they raise an exception.
- Use them from the main thread. Events run there too.
- Every property and event has a hint in the Object Inspector.

After you update the package, rebuild Lazarus so the installed components match.

## THIDKeyboard

```pascal
HIDKeyboard1.TypeText('Grüße, 中, 😀');   // characters
HIDKeyboard1.PressKey(VK_RETURN);         // a key
```

`TypeText` types characters, whatever the keyboard layout. `PressKey` presses a
key, and the user's layout decides what that key means. Wayland has one
exception: with the udev rule installed, plain text is typed as on a US keyboard
until the desktop has allowed text through its portal. See
[WAYLAND.md](WAYLAND.md#keyboard-and-mouse).

| | |
|---|---|
| `TypingInterval` | extra milliseconds between characters |
| `Modifiers` | Ctrl, Alt and Shift held during `PressKey`; `TypeText` ignores it |
| `KeyDown`, `KeyUp` | hold a key and let it go |
| `PermissionNote` | Wayland: your text, shown once before the desktop asks for permission. `%s` becomes the program's title |
| `WaylandUnicode` | Wayland: False refuses text that needs the desktop's permission; see [WAYLAND.md](WAYLAND.md) |

Always pair `KeyDown` with `KeyUp`, in a `try/finally` if anything can go wrong
in between. The component does not release held keys when it is freed.

## THIDMouse

```pascal
HIDMouse1.MoveTo(100, 100);
HIDMouse1.Click;                    // left button
HIDMouse1.Click(mbRight);
HIDMouse1.Scroll(-3);               // three steps down
```

To drag, call `ButtonDown`, `MoveTo`, then `ButtonUp`.

| | |
|---|---|
| `MovementDuration` | milliseconds the pointer takes to get there; 0 jumps |
| `RelativeTo` | a control on your form; `MoveTo` then counts from its corner |
| `RelativeWindow` | a `THIDWindow`; `MoveTo` then counts from the inside corner of that window, below the title bar. It wins over `RelativeTo` |
| `Modifiers` | Ctrl, Alt and Shift held during mouse actions |
| `DoubleClick` | a double-click |
| `MoveToWindow` | the same as `RelativeWindow`, for a window handle |

With neither `RelativeTo` nor `RelativeWindow` set, coordinates are screen
coordinates. On Wayland those are the only kind that work.

`mbExtra1` and `mbExtra2` are the back and forward buttons. Lazarus
programs built for GTK3 do not receive them.

## THIDWindow

This clicks 200,150 inside another program's window, wherever that window is:

```pascal
HIDWindow1.WindowTitle := 'Text Editor';
if HIDWindow1.Find then
begin
  HIDWindow1.Activate;
  HIDMouse1.RelativeWindow := HIDWindow1;
  HIDMouse1.MoveTo(200, 150);
  HIDMouse1.Click;
end;
```

| Search by | |
|---|---|
| `WindowTitle`, `WindowClass` | any part of the title or class, any case. Blank matches everything |
| `ProcessID` | 0 matches every process |
| `ExactMatch` | True needs the whole title or class to match |
| `VisibleOnly` | True, the default, skips hidden windows. On Windows a minimized window still counts as visible |

If you set more than one, they all have to match.

| Method | |
|---|---|
| `Find` | the first match; its handle goes in `Handle` |
| `FindAll` | a `TList` of handles, which you free |
| `WaitForWindow` | keeps looking for `WaitTimeout` milliseconds (5000), then runs `OnFound` or `OnTimeout` |
| `CancelWait` | stops waiting without an event |
| `Activate`, `MoveTo`, `Resize`, `Minimize`, `Restore`, `GetInfo` | work on the window it found |

`WaitForWindow` returns right away and uses a timer. True means the window was
found or the wait has started, so do your work in `OnFound`. In a console
program, call `Find` in a loop.

`Activate` returning True means the system accepted the request. It can still
refuse to change the focus. If the wrong window would be a problem, check
`WindowMgr.GetActiveWindow` before you type.

## THIDScreenshot

```pascal
if HIDScreenshot1.Capture then
  Image1.Picture.Assign(HIDScreenshot1.Bitmap);
```

| `Source` | What it captures |
|---|---|
| `hcsDesktop` | all the monitors |
| `hcsMonitor` | one monitor: `MonitorIndex` is an index into `Screen.Monitors`, or -1 for the primary |
| `hcsWindow` | the window named in `WindowTitle`, or the active one if it is blank |
| `hcsRegion` | the rectangle in `RegionLeft`, `RegionTop`, `RegionWidth` and `RegionHeight` |
| `hcsSelection` | a rectangle the user drags out. Escape or a right-click cancels |

- A window is brought to the front, and then the screen is read. Minimized
  windows and parts that are off the screen cannot be captured.
- After a selection, the rectangle is kept in the `Region` properties. Switch
  to `hcsRegion` to capture the same place again.
- If the user cancels, `Capture` returns False with an empty `LastError`, and
  `OnError` does not run.
- Coordinates can be negative for a monitor left of or above the primary one.
- The next capture replaces `Bitmap`, so copy it if you want to keep it.
- `CaptureArea` takes a `TRect` and `CaptureWindow` takes a window handle.

## THIDHotkey

Set `ShortCut`, set `Enabled` to True and write `OnHotkey`. Use one component
for each shortcut.

| | |
|---|---|
| `Registered` | True if the system accepted the shortcut |
| `OnError`, `LastError` | why it did not, for example because another program has it |
| `RegisterHotkey`, `UnregisterHotkey` | do it from code |

The shortcut can be nearly any key, with Ctrl, Alt and Shift. If the system has
no such key, `OnError` says so. On a Mac the function keys stop at F20. Set `Enabled` to False to give the shortcut back; freeing the component does that too.

**The user is still holding the keys when `OnHotkey` runs.** `TypeText` lets go
of them before it types. `PressKey` and the mouse do not, so wait for the user
to let go before you use those. `TypeAfterHotkey` in the demo shows how.

Hotkeys do not work on Wayland yet. To use them without the component, see
[HOTKEY_USAGE.md](lazhidcontrol/HOTKEY_USAGE.md).

## THIDInputMonitor

For recording a task and playing it back with `THIDKeyboard` and `THIDMouse`. It
reports key presses and mouse clicks while the user works, in your program and in
others.

| | |
|---|---|
| `OnKeyPress` | the key as an LCL virtual key, and the modifiers held with it |
| `OnMouseClick` | the button and its screen position |
| `WatchKeys`, `WatchClicks` | what to watch; set them before `Enabled` |
| `WatchingKeys`, `WatchingClicks` | what is really running |

**Tell the user when it is recording.** It receives everything typed, passwords
included, so turn it on only for the recording and off again after.

macOS needs the user's permission under Input Monitoring. Wayland needs a udev
rule and cannot report clicks, so set `WatchClicks` to False there or `OnError`
will run. `THIDPermission` asks for the permission on both.

## THIDClipboardMonitor

`OnChanged` runs when something new is on the clipboard. The component does not
read the contents, so use the LCL's `Clipboard` in your handler.

- What was already there when you enable it does not count as a change.
- It checks every `PollInterval` milliseconds (250). Several changes in between
  can give one event.
- Copying the same thing twice can give two events.
- On X11 it watches the normal clipboard, not the middle-click selection.
- `Check` does one check by hand. An error turns monitoring off.

## THIDSystemIdle

`OnIdle` runs once when nobody has touched the mouse or keyboard for
`IdleThreshold` milliseconds (60000). `OnActive` runs once when they come back.

- It checks every `PollInterval` milliseconds (1000).
- If the first check finds the session already idle that long, `OnIdle` runs
  right away. KDE and wlroots desktops on Wayland do not report idle time from
  before that check.
- `IsIdle` and `IdleMilliseconds` have the latest result.
- `Check` does one check by hand, and works in a console program.
- An error turns monitoring off. Set `Enabled` again to retry.
- This is about the whole session, not your program. Input sent by a program
  may count as activity.

## THIDPowerMonitor

| | |
|---|---|
| `OnSuspend`, `OnResume` | the computer is going to sleep, or woke up |
| `OnPowerChanged` | the power source, battery level or charging changed |
| `PowerSource` | `psAC`, `psBattery` or `psUnknown` |
| `BatteryPercent` | 0 to 100, or -1 if there is no battery |
| `Charging` | True while charging |
| `Refresh` | reads the status now |

`OnSuspend` cannot delay the sleep, and a busy program may not get it until
after the computer wakes up. Keep the handler short. An error turns monitoring
off; set `Enabled` again to retry.

Sleep and wake were tested on Linux only.

## THIDPermission

macOS and Wayland want the user's permission for some of this. Set `Needs` to
what your program does, then call `Ask`:

```pascal
HIDPermission1.Needs := [hnInput, hnWatching];
if not HIDPermission1.Ask then
  ShowMessage('Typing and recording are not allowed yet.');
```

| `Needs` | For |
|---|---|
| `hnInput` | `THIDKeyboard` and `THIDMouse` |
| `hnWatching` | `THIDInputMonitor` |
| `hnCapture` | screenshots of other programs' windows, on macOS |

`Ask` shows a dialog that explains what is being allowed, then does it. It
returns True when nothing is missing. To make your own dialog, use `Missing`,
`Granted`, `Explanation`, `Details` and `Grant`. `Revoke` removes the udev rules
on Wayland and opens the settings page on macOS, where the user can untick your
program.

- **Windows and X11:** nothing to ask. `Granted` is always True.
- **macOS:** the system shows its own prompts, and the user ticks your program
  under Privacy & Security. Accessibility works at once. Input Monitoring and
  Screen Recording work the next time your program starts.
- **Wayland:** the system asks for the administrator password and installs a
  small udev rule. If your program only types and clicks, KDE does its own
  asking and nothing is installed. See [WAYLAND.md](WAYLAND.md).

## Without a form

The components are built on units you can call yourself:

```pascal
uses HIDMouseAndKeyInput, Controls, LCLType;

KeyInput.PressString('Hello World!');
KeyInput.Press(VK_RETURN);

KeyInput.Down(VK_CONTROL);           // Ctrl+C
KeyInput.Press(VK_C);
KeyInput.Up(VK_CONTROL);

MouseInput.Move([], 100, 100, 500);  // take 500 ms to get there
MouseInput.Click(mbLeft, []);

MouseInput.Down(mbLeft, []);         // drag
MouseInput.Move([], 300, 300, 1000);
MouseInput.Up(mbLeft, []);
```

If this is all you need, **Use → Add to Project** is enough; you do not have to
install the package. For windows, call `EnsureWindowManager` from the
`WindowManager` unit, then use `WindowMgr`. It is nil on Wayland.

`KeyInput.OnBeforeChar` runs before each character that `PressString` types.
Set `Go` to False to stop.

## The demo

[AutomationDemo.lpi](examples/automation/AutomationDemo.lpi) has every component
on one form:

- **Typing** types a page of Unicode text into the box beside it and compares
  the two. Ctrl+Shift+F9, or a countdown, types it into another program.
- **Mouse** moves, clicks and scrolls.
- **Windows** lists other programs' windows and controls them.
- **Screenshot** has every kind of capture. Ctrl+Shift+F10 captures from
  anywhere.
- **Idle, power, clipboard** shows the three monitors.

Tick the box at the bottom to see `THIDInputMonitor` at work: the last key and
click appear in the status bar. It is off until you do.

## System notes

**X11.** Clipboard changes need `libXfixes`, idle time `libXss`, watching input
`libXi`, and screenshots use `libXcomposite` and `libXext`. They are loaded when
needed. To try things without risking your own desktop, run them in a nested X
server such as Xephyr; [the hidctl guide](hidctl/README.md#testing-in-a-nested-x-server)
shows how. Power status comes from UPower, and sleep and wake from logind. If
UPower is missing, sleep and wake still work.

**Windows.** A program cannot send input to one running as administrator unless
it is running as administrator too.

**macOS.** Typing, the mouse and window control need *Accessibility*. Watching
keys needs *Input Monitoring*. Screenshots of other programs need *Screen
Recording*. Hotkeys, the clipboard, idle time and power need nothing. There are
no window classes, so `WindowClass` is the application's name. Minimized windows
are not listed, so keep the handle if you want to restore one.

**Wayland.** [WAYLAND.md](WAYLAND.md) has what works, what the user is asked and
the udev rules.
