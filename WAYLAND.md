# Wayland

[Back to the README](README.md)

A Wayland desktop keeps programs away from each other, so some things need the
user's permission and some cannot be done at all. I tested on KDE
Plasma 6. GNOME has the same portals but has not been tried.

| | |
|---|---|
| Typing, keys, clicks, scrolling | ✅ the desktop asks once |
| Watching keys | ✅ needs the administrator password once |
| Screenshots | ✅ the desktop may ask the first time |
| Clipboard, idle time, power | ✅ nothing to ask |
| Mouse positions relative to a window or control | ❌ use screen coordinates |
| Finding or controlling windows | ❌ |
| Watching clicks | ❌ |
| Back and forward mouse buttons | ❌ the code sends a left click instead |
| Global hotkeys | ❌ not written yet |

## What the user sees

**If your program types or clicks,** the desktop asks whether it may control
input devices. There is no password. If the user lets the desktop remember the
answer, it does not ask again. Set `THIDKeyboard.PermissionNote` to explain why
you need it; it is shown just before the desktop's question.

**If your program also watches the keyboard,** no desktop portal offers that.
Put a `THIDPermission` on the form, set both `hnInput` and `hnWatching` in
`Needs`, and call `Ask`. It explains what is being allowed, then the system
asks for the administrator password and two small udev rules are installed.
Typing and the mouse then use the kernel's virtual devices, without the
desktop's question.

There is one exception. A virtual keyboard can only press keys, so é, € and
emoji still go through the desktop, and it asks the first time one comes up.
Turn `THIDKeyboard.WaylandUnicode` off and it never asks; `TypeText` raises an
exception on such text instead.

Desktops without the RemoteDesktop portal, such as Sway, need the password for
typing too.

## The udev rules

`THIDPermission` writes these. You can also add them by hand:

```
# /etc/udev/rules.d/60-lazhidcontrol-uinput.rules
KERNEL=="uinput", SUBSYSTEM=="misc", TAG+="uaccess", OPTIONS+="static_node=uinput"

# /etc/udev/rules.d/60-lazhidcontrol-input.rules
SUBSYSTEM=="input", KERNEL=="event*", TAG+="uaccess"
```

The first is for typing and the mouse, the second for watching the keyboard.
Then run `sudo udevadm control --reload && sudo udevadm trigger`.

**Tell the user what this means.** The access goes to whoever is sitting at the
computer and every program they run, not only to yours. To take it back, call
`Revoke`, or delete the files and run the command above again. A program that
already has a device open keeps it until it exits, and the user should log out
and in to be sure.

## How it works

### Keyboard and mouse

The package picks one of two ways at the first input. If the program can write
to `/dev/uinput`, it uses the kernel's
[uinput](https://docs.kernel.org/input/uinput.html) virtual devices. Otherwise
it uses the desktop's `org.freedesktop.portal.RemoteDesktop`.

With **uinput**, plain text is typed as a US keyboard would type it, and the
state of the lock keys cannot be read. Once text has needed the portal, all
typed text goes through it, which keeps it in order and right on any layout. If
the user says no, the characters that need it are skipped.

With **the portal**:

- Text goes as characters, so the keyboard layout does not matter.
- The answer is saved in `wayland-input.token` in the application's
  configuration directory (`GetAppConfigDir`). Delete it to be asked again.
- KDE shows a "remote control session started" notice on each run.
- KDE puts its question behind a full-screen window, so ask before you go full
  screen.
- The portal can only move the pointer by an amount, so each move first pushes
  it into the top right corner and counts from there. That is exact on one
  screen. More than one screen has not been tried.

`THIDMouse` raises an exception if `RelativeTo` or `RelativeWindow` is set. A
Wayland program is not told where windows are, its own included.

### Screenshots

These come from `org.freedesktop.portal.Screenshot`. It returns the whole
desktop, and `THIDScreenshot` cuts out the monitor, region or selection.

### Watching input

`THIDInputMonitor` reads `/dev/input/event*`. You get every key with its
modifiers, from any keyboard, including one plugged in later. Letters are
reported as on a US keyboard, because the kernel does not know the layout.

Clicks are not watched, because nothing can say where the pointer was.
`OnError` reports that. [TODO.md](TODO.md) has a plan for fixing it.

### Clipboard and idle time

Clipboard changes come through XWayland, which passes on what Wayland programs
copy. A GTK program that cannot reach XWayland only hears about changes while it
has the focus.

Idle time comes from GNOME's idle monitor, the compositor's
`ext-idle-notify` protocol or the freedesktop ScreenSaver service, tried
in that order. KDE and the wlroots
desktops use `ext-idle-notify`. It does not know about idle time before
the first check, it starts counting after one second without input, and it can
be up to one `PollInterval` behind.

### Global hotkeys

These need the `GlobalShortcuts` portal (KDE Plasma, GNOME 48 and later,
Hyprland), and that unit is still a stub. KDE turns away an ordinary program
with "an app id is required". The program has to register an id through
`org.freedesktop.host.portal.Registry` before any other portal call, and the id
has to match an installed `.desktop` file. With both in place, a test script on
Plasma 6 got its shortcut, so it can be done for installed programs.

### XWayland

A GTK2 program on Wayland runs through XWayland. X11 calls made there only
reach other XWayland programs, so the package does not fall back to its X11
input and window code on Wayland.
