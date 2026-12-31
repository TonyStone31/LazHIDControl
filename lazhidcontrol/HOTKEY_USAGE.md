# Hotkeys without the component

[Back to the manual](../MANUAL.md)

On a form, [THIDHotkey](../MANUAL.md#thidhotkey) is easier. This is the
`HotkeyInput` unit underneath it.

```pascal
uses HotkeyInput, HIDMouseAndKeyInput, LCLType;

// in the form: MyHotkey: THotkey;

procedure TForm1.FormCreate(Sender: TObject);
begin
  MyHotkey := CreateHotkey(VK_F9, [ssCtrl, ssShift], @HotkeyPressed);
  try
    MyHotkey.Register;
    if not MyHotkey.Registered then
      ShowMessage('Hotkeys do not work on this desktop.');
  except
    on E: EHotkeyError do ShowMessage(E.Message);
  end;
end;

procedure TForm1.FormDestroy(Sender: TObject);
begin
  MyHotkey.Free;   // this also gives the hotkey back
end;

procedure TForm1.HotkeyPressed(Sender: TObject; Key: Word; Shift: TShiftState);
begin
  KeyInput.PressString('Text typed by a hotkey');
end;
```

`Register` raises `EHotkeyError` if the system refuses the combination, and the
message says why. On Wayland it raises nothing and `Registered` stays False.

- **Keys:** nearly any key, F1 to F24 included. On a Mac they stop at F20.
  `Register` raises an error for a key the system does not have.
- **Modifiers:** `ssCtrl`, `ssShift` and `ssAlt`, in any combination.
- **Threads:** register from the main thread. The handler runs there too, from
  the message loop, so it may free any hotkey, its own included.
- **Holding the keys down** does not repeat the hotkey on Windows and X11.

## The keys are still down

When the handler runs, the user is still holding Ctrl or Shift. `PressString`
lets go of them before it types. `KeyInput.Press` and the mouse do not, so a
click could become a Ctrl+click. Wait for the user to let go before you use
those.

## What it uses

| | |
|---|---|
| Windows | `RegisterHotKey` |
| X11 | `XGrabKey`, on its own X connection |
| macOS | Carbon's `RegisterEventHotKey`; no permission needed |
| Wayland | not written yet; [WAYLAND.md](../WAYLAND.md#global-hotkeys) says what it takes |
