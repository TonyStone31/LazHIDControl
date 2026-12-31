unit WaylandMouseAndKeyInput;

{$mode objfpc}{$H+}
// Copyright (c) 2026 Tony Stone. 0BSD.

{ Keyboard and mouse for Wayland sessions, which give no program XTest's
  kind of access.  There are two roads.

  The kernel's uinput: two virtual devices the compositor reads like
  hardware, on any compositor.  It needs write access to /dev/uinput, the
  udev rule THIDPermission installs - one password, and the same one a
  program that watches the keyboard needs anyway.  It presses keys, not
  characters: text comes out as a US layout types it, nothing beyond ASCII.

  The desktop's RemoteDesktop portal, on KDE and GNOME: no password and no
  file; the desktop asks the user once and hands back a token for the yes,
  kept in the application's configuration directory.  It types any
  character whatever the layout, but only moves the pointer by an amount.

  uinput is taken when it is open to us already, so a program that has the
  rule meets the portal only for text uinput cannot type; otherwise the
  portal.  Nothing reports the lock keys on either road. }

interface

uses
  Classes, SysUtils, Controls, Forms, LCLType, BaseUnix, Unix,
  HIDKeyInputIntf, HIDMouseInputIntf;

type
  TWaylandMouseInput = class(TMouseInput)
  protected
    procedure DoDown(Button: TMouseButton); override;
    procedure DoMove(ScreenX, ScreenY: integer); override;
    procedure DoUp(Button: TMouseButton); override;
    procedure DoScrollUp; override;
    procedure DoScrollDown; override;
  end;

  TWaylandKeyInput = class(TKeyInput)
  protected
    procedure DoDown(Key: word); override;
    procedure DoUp(Key: word); override;
  public
    procedure PressUnicodeChar(unicode: cardinal); override;
    procedure PressASCIIChar(ch: char); override;
    function GetCapsLockState: boolean; override;
    function GetNumLockState: boolean; override;
    function GetScrollLockState: boolean; override;
    procedure ToggleCapsLock; override;
    procedure ToggleNumLock; override;
    procedure ToggleScrollLock; override;
  end;

function InitializeWaylandMouseInput: TMouseInput;
function InitializeWaylandKeyInput: TKeyInput;

// Picks the road at the first input, asking the desktop if it must.
// Empty when input works, else why it does not.
function WaylandInputProblem: string;
// True when this desktop has the RemoteDesktop portal.
function RemoteControlOffered: boolean;
// True when text beyond ASCII would need the portal's question.
function TextNeedsPortal: boolean;

var
  // Shown once, just before the desktop's own question; %s is the program's
  // title.  THIDKeyboard sets it.  Empty shows nothing.
  PortalNote: string = '';
  // False never opens the portal for text while uinput is the road.
  PortalForText: boolean = True;

implementation

uses Dialogs, dbus, LinuxPortal, LinuxKeyCodes;

// Where the desktop's token for this application is kept.
function TokenFile: string;
begin
  Result := GetAppConfigDir(False) + 'wayland-input.token';
end;

function SavedToken: string;
begin
  Result := '';
  if FileExists(TokenFile) then
    with TStringList.Create do
    try
      LoadFromFile(TokenFile);
      Result := Trim(Text);
    finally
      Free;
    end;
end;

procedure SaveToken(const Token: string);
begin
  if (Token = '') or (Token = SavedToken) then Exit;
  if ForceDirectories(ExtractFileDir(TokenFile)) then
    with TStringList.Create do
    try
      Add(Token);
      SaveToFile(TokenFile);
    finally
      Free;
    end;
end;

const
  EV_SYN = 0;
  EV_KEY = 1;
  EV_REL = 2;
  EV_ABS = 3;
  REL_WHEEL = 8;
  ABS_X = 0;
  ABS_Y = 1;
  BTN_LEFT = $110;
  BTN_RIGHT = $111;
  BTN_MIDDLE = $112;
  // the back and forward buttons
  BTN_SIDE = $113;
  BTN_EXTRA = $114;
  AbsMax = 32767;

  UI_SET_EVBIT = $40045564;
  UI_SET_KEYBIT = $40045565;
  UI_SET_RELBIT = $40045566;
  UI_SET_ABSBIT = $40045567;
  UI_DEV_CREATE = $5501;
  UI_DEV_DESTROY = $5502;

type
  // struct uinput_user_dev
  TDeviceSetup = record
    Name: array[0..79] of char;
    BusType, Vendor, Product, Version: word;
    EffectsMax: longword;
    AbsMaximum, AbsMinimum, AbsFuzz, AbsFlat: array[0..63] of longint;
  end;

  // struct input_event
  TInputEvent = record
    Time: TTimeVal;
    Kind, Code: word;
    Value: longint;
  end;

var
  KeyboardFD: cint = -1;
  PointerFD: cint = -1;
  Tried: boolean = False;
  ButtonWentDown: QWord = 0;

procedure Emit(FD: cint; Kind, Code: word; Value: longint);
var
  Event: TInputEvent;
begin
  Event := Default(TInputEvent);
  Event.Kind := Kind;
  Event.Code := Code;
  Event.Value := Value;
  fpWrite(FD, Event, SizeOf(Event));
end;

procedure Send(FD: cint; Kind, Code: word; Value: longint);
begin
  Emit(FD, Kind, Code, Value);
  Emit(FD, EV_SYN, 0, 0);
end;

{ The pointer is modelled on a virtual machine's tablet - absolute X and Y,
  five buttons and a wheel - which compositors treat as a mouse that can
  be put anywhere on the desktop. }
function UInputReady: boolean;
var
  Setup: TDeviceSetup;
  Code: integer;
begin
  if not Tried then
  begin
    KeyboardFD := fpOpen('/dev/uinput', O_WRONLY or O_NONBLOCK);
    PointerFD := fpOpen('/dev/uinput', O_WRONLY or O_NONBLOCK);
    // access can be granted while the program runs, so a failure is tried again
    Tried := (KeyboardFD >= 0) and (PointerFD >= 0);
    if Tried then
    begin
      Setup := Default(TDeviceSetup);
      Setup.Name := 'LazHIDControl keyboard';
      Setup.BusType := 6; // BUS_VIRTUAL
      fpIOCtl(KeyboardFD, UI_SET_EVBIT, Pointer(EV_KEY));
      for Code := 1 to 248 do
        fpIOCtl(KeyboardFD, UI_SET_KEYBIT, Pointer(PtrUInt(Code)));
      fpWrite(KeyboardFD, Setup, SizeOf(Setup));
      fpIOCtl(KeyboardFD, UI_DEV_CREATE, nil);

      Setup.Name := 'LazHIDControl pointer';
      Setup.AbsMaximum[ABS_X] := AbsMax;
      Setup.AbsMaximum[ABS_Y] := AbsMax;
      fpIOCtl(PointerFD, UI_SET_EVBIT, Pointer(EV_KEY));
      fpIOCtl(PointerFD, UI_SET_KEYBIT, Pointer(BTN_LEFT));
      fpIOCtl(PointerFD, UI_SET_KEYBIT, Pointer(BTN_RIGHT));
      fpIOCtl(PointerFD, UI_SET_KEYBIT, Pointer(BTN_MIDDLE));
      fpIOCtl(PointerFD, UI_SET_KEYBIT, Pointer(BTN_SIDE));
      fpIOCtl(PointerFD, UI_SET_KEYBIT, Pointer(BTN_EXTRA));
      fpIOCtl(PointerFD, UI_SET_EVBIT, Pointer(EV_ABS));
      fpIOCtl(PointerFD, UI_SET_ABSBIT, Pointer(ABS_X));
      fpIOCtl(PointerFD, UI_SET_ABSBIT, Pointer(ABS_Y));
      fpIOCtl(PointerFD, UI_SET_EVBIT, Pointer(EV_REL));
      fpIOCtl(PointerFD, UI_SET_RELBIT, Pointer(REL_WHEEL));
      fpWrite(PointerFD, Setup, SizeOf(Setup));
      fpIOCtl(PointerFD, UI_DEV_CREATE, nil);
      // the compositor needs a moment to notice new hardware
      Sleep(700);
    end;
  end;
  Result := (KeyboardFD >= 0) and (PointerFD >= 0);
end;

{ The portal: a session, the devices chosen in it, and Start, which is
  where the desktop asks the user. }

const
  RemoteDesktop = 'org.freedesktop.portal.RemoteDesktop';

var
  Portal: PDBusConnection = nil;
  Looked: boolean = False;
  PortalTried: boolean = False;
  PortalOpen: boolean = False;
  Session: string = '';

function RemoteControlOffered: boolean;
begin
  if not Looked then
  begin
    Looked := True;
    Portal := PortalConnect;
    if (Portal <> nil) and (PortalVersion(Portal, RemoteDesktop) = 0) then PortalClose(Portal);
  end;
  Result := Portal <> nil;
end;

function NewCall(const Method: string; out Args: DBusMessageIter): PDBusMessage;
var
  Path: PChar;
begin
  Result := dbus_message_new_method_call(PortalName, PortalPath, RemoteDesktop, PChar(Method));
  dbus_message_iter_init_append(Result, @Args);
  // every call but CreateSession starts with the session
  Path := PChar(Session);
  if Session <> '' then dbus_message_iter_append_basic(@Args, DBUS_TYPE_OBJECT_PATH, @Path);
end;

function Ask(const Method: string; WaitMs: cardinal): boolean;
const
  KeyboardAndPointer: dbus_uint32_t = 3;
  UntilRevoked: dbus_uint32_t = 2;
var
  Call: PDBusMessage;
  Args, Options: DBusMessageIter;
  Token, Parent, Restore: PChar;
  Key, Value, Saved: string;
begin
  Call := NewCall(Method, Args);
  Parent := '';
  if Method = 'Start' then dbus_message_iter_append_basic(@Args, DBUS_TYPE_STRING, @Parent);
  // the token names the request object, and the method's own name will do
  Token := PChar(Method);
  Key := '';
  dbus_message_iter_open_container(@Args, DBUS_TYPE_ARRAY, '{sv}', @Options);
  AddOption(Options, 'handle_token', DBUS_TYPE_STRING, 's', @Token);
  if Method = 'CreateSession' then
  begin
    AddOption(Options, 'session_handle_token', DBUS_TYPE_STRING, 's', @Token);
    Key := 'session_handle';
  end;
  if Method = 'SelectDevices' then
  begin
    AddOption(Options, 'types', DBUS_TYPE_UINT32, 'u', @KeyboardAndPointer);
    // ask the desktop to remember the answer, and hand back what it remembered last time
    AddOption(Options, 'persist_mode', DBUS_TYPE_UINT32, 'u', @UntilRevoked);
    Saved := SavedToken;
    Restore := PChar(Saved);
    if Saved <> '' then AddOption(Options, 'restore_token', DBUS_TYPE_STRING, 's', @Restore);
  end;
  if Method = 'Start' then Key := 'restore_token';
  dbus_message_iter_close_container(@Args, @Options);
  Result := PortalAsk(Portal, Call, WaitMs, Key, Value);
  if Method = 'CreateSession' then
  begin
    Session := Value;
    Result := Result and (Session <> '');
  end;
  // the token can change each time; the latest is the one that works next run
  if Result and (Method = 'Start') then SaveToken(Value);
end;

function PortalReady: boolean;
var
  Asking: boolean;
begin
  if not PortalTried and RemoteControlOffered then
  begin
    PortalTried := True;
    // a remembered yes needs no explaining
    Asking := SavedToken = '';
    if Asking and (PortalNote <> '') then MessageDlg(StringReplace(PortalNote, '%s', Application.Title, []), mtInformation, [mbOK], 0);
    PortalOpen := Ask('CreateSession', 5000) and Ask('SelectDevices', 5000) and Ask('Start', 60000);
    // the question took the focus; wait for it to go back where the input is going
    if PortalOpen and Asking then Sleep(500);
  end;
  Result := PortalOpen;
end;

// One of the portal's Notify calls: the session, no options, then Values typed by Kinds - i, u or d each.
procedure Notify(const Method, Kinds: string; const Values: array of double);
var
  Call, Reply: PDBusMessage;
  Args, Options: DBusMessageIter;
  I: integer;
  Int: dbus_int32_t;
  UInt: dbus_uint32_t;
  real: double;
begin
  Call := NewCall(Method, Args);
  dbus_message_iter_open_container(@Args, DBUS_TYPE_ARRAY, '{sv}', @Options);
  dbus_message_iter_close_container(@Args, @Options);
  for I := 0 to High(Values) do
    case Kinds[I + 1] of
      'i':
      begin
        Int := Round(Values[I]);
        dbus_message_iter_append_basic(@Args, DBUS_TYPE_INT32, @Int);
      end;
      'u':
      begin
        UInt := Round(Values[I]);
        dbus_message_iter_append_basic(@Args, DBUS_TYPE_UINT32, @UInt);
      end;
      else
      begin
        real := Values[I];
        dbus_message_iter_append_basic(@Args, DBUS_TYPE_DOUBLE, @real);
      end;
    end;
  // waiting for the reply keeps the events in order
  Reply := dbus_connection_send_with_reply_and_block(Portal, Call, 1000, nil);
  dbus_message_unref(Call);
  if Reply <> nil then dbus_message_unref(Reply);
end;

// Latin-1 keysyms are the code points; the rest of Unicode is $01000000 up.
procedure TypeChar(Code: cardinal);
begin
  if Code >= $100 then Code := $01000000 + Code;
  Notify('NotifyKeyboardKeysym', 'iu', [Code, 1]);
  Notify('NotifyKeyboardKeysym', 'iu', [Code, 0]);
end;

{ Which road, chosen at the first input.  A failure is tried again each
  time, since access can be granted while the program runs. }

var
  Road: (Undecided, Kernel, Desktop) = Undecided;

function Chosen: boolean;
begin
  if Road = Undecided then
    if UInputReady then Road := Kernel
    else if PortalReady then Road := Desktop;
  Result := Road <> Undecided;
end;

function WaylandInputProblem: string;
begin
  if Chosen then Result := ''
  else if PortalTried then Result := 'The desktop did not allow this program to control the keyboard and mouse.'
  else
    Result := 'Wayland input needs the desktop''s remote control portal, or write access to /dev/uinput: THIDPermission gets that, or the manual has the udev rule.';
end;

function TextNeedsPortal: boolean;
begin
  Result := Chosen and (Road = Kernel) and not PortalOpen;
end;

procedure PressKey(Code: word; State: integer);
begin
  if (Code = 0) or not Chosen then Exit;
  if Road = Desktop then Notify('NotifyKeyboardKeycode', 'iu', [Code, State])
  else
    Send(KeyboardFD, EV_KEY, Code, State);
end;

procedure PressButton(Which: TMouseButton; State: integer);
var
  Code: word;
begin
  if not Chosen then Exit;
  case Which of
    mbRight: Code := BTN_RIGHT;
    mbMiddle: Code := BTN_MIDDLE;
    mbExtra1: Code := BTN_SIDE;
    mbExtra2: Code := BTN_EXTRA;
    else
      Code := BTN_LEFT;
  end;
  if Road = Desktop then Notify('NotifyPointerButton', 'iu', [Code, State])
  else
    Send(PointerFD, EV_KEY, Code, State);
end;

// Positive is up.
procedure Turn(Steps: integer);
begin
  if not Chosen then Exit;
  if Road = Desktop then Notify('NotifyPointerAxisDiscrete', 'ui', [0, -Steps])
  else
    Send(PointerFD, EV_REL, REL_WHEEL, Steps);
end;

{ TWaylandMouseInput }

procedure TWaylandMouseInput.DoDown(Button: TMouseButton);
begin
  PressButton(Button, 1);
  ButtonWentDown := GetTickCount64;
end;

procedure TWaylandMouseInput.DoUp(Button: TMouseButton);
begin
  // a press and release in the same instant is not always taken for a click
  while GetTickCount64 - ButtonWentDown < 40 do Sleep(5);
  PressButton(Button, 0);
end;

procedure TWaylandMouseInput.DoMove(ScreenX, ScreenY: integer);
var
  Right: integer;
begin
  if not Chosen then Exit;
  if Road = Desktop then
  begin
    // The portal moves the pointer by an amount and nothing says where it
    // is, so it goes into the top right corner first - which no desktop
    // acts on unless told to - and comes back from there.
    Right := Screen.DesktopLeft + Screen.DesktopWidth - 1;
    Notify('NotifyPointerMotion', 'dd', [AbsMax, -AbsMax]);
    Notify('NotifyPointerMotion', 'dd', [ScreenX - Right, ScreenY - Screen.DesktopTop]);
    Exit;
  end;
  Emit(PointerFD, EV_ABS, ABS_X, MulDiv(ScreenX - Screen.DesktopLeft, AbsMax, Screen.DesktopWidth - 1));
  Emit(PointerFD, EV_ABS, ABS_Y, MulDiv(ScreenY - Screen.DesktopTop, AbsMax, Screen.DesktopHeight - 1));
  Emit(PointerFD, EV_SYN, 0, 0);
end;

procedure TWaylandMouseInput.DoScrollUp;
begin
  Turn(1);
end;

procedure TWaylandMouseInput.DoScrollDown;
begin
  Turn(-1);
end;

{ TWaylandKeyInput }

procedure TWaylandKeyInput.DoDown(Key: word);
begin
  PressKey(KernelKey(Key), 1);
end;

procedure TWaylandKeyInput.DoUp(Key: word);
begin
  PressKey(KernelKey(Key), 0);
end;

procedure TWaylandKeyInput.PressUnicodeChar(unicode: cardinal);
begin
  // what uinput cannot type, the portal can, if asking for it is allowed
  if Chosen and ((Road = Desktop) or PortalForText) and PortalReady then TypeChar(unicode);
end;

procedure TWaylandKeyInput.PressASCIIChar(ch: char);
begin
  // once the portal is open all text goes that way: one road keeps it in
  // order, and it comes out right on any layout
  if PortalOpen and (ch >= ' ') then TypeChar(Ord(ch))
  else
    inherited PressASCIIChar(ch);
end;

function TWaylandKeyInput.GetCapsLockState: boolean;
begin
  Result := False;
end;

function TWaylandKeyInput.GetNumLockState: boolean;
begin
  Result := False;
end;

function TWaylandKeyInput.GetScrollLockState: boolean;
begin
  Result := False;
end;

procedure TWaylandKeyInput.ToggleCapsLock;
begin
  Press(VK_CAPITAL);
end;

procedure TWaylandKeyInput.ToggleNumLock;
begin
  Press(VK_NUMLOCK);
end;

procedure TWaylandKeyInput.ToggleScrollLock;
begin
  Press(VK_SCROLL);
end;

function InitializeWaylandMouseInput: TMouseInput;
begin
  Result := TWaylandMouseInput.Create;
end;

function InitializeWaylandKeyInput: TKeyInput;
begin
  Result := TWaylandKeyInput.Create;
end;

finalization
  PortalClose(Portal);
  if KeyboardFD >= 0 then
  begin
    fpIOCtl(KeyboardFD, UI_DEV_DESTROY, nil);
    fpClose(KeyboardFD);
  end;
  if PointerFD >= 0 then
  begin
    fpIOCtl(PointerFD, UI_DEV_DESTROY, nil);
    fpClose(PointerFD);
  end;
end.
