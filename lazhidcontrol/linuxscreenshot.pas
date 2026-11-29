unit LinuxScreenshot;

{$mode objfpc}{$H+}
// Copyright (c) 2026 Tony Stone. 0BSD.

{ A picture of the desktop from org.freedesktop.portal.Screenshot - the way a
  Wayland session hands one out, since a program there cannot read the screen
  itself.  The desktop may ask the user for permission the first time. }

interface

uses Classes, Graphics;

function PortalScreenshot(Destination: TBitmap; out Message: string): boolean;

{ Reads one rectangle of an X11 screen straight from the server. The GTK3
  widgetset fetches the whole desktop for any rectangle, far too slow to
  repeat many times a second on large monitors. False when the rectangle is
  not all on the screen or the pixels are not plain 32-bit ones; the caller
  then takes the widgetset's road. }
function XScreenArea(const Area: TRect; Destination: TBitmap): boolean;

implementation

uses SysUtils, URIParser, dbus, LinuxPortal, GraphType, x, xlib, xutil;

var
  // one connection, kept; opening one per picture would cost more than the picture
  GrabDisplay: PDisplay;

function XScreenArea(const Area: TRect; Destination: TBitmap): boolean;
var
  Root: TWindow;
  Image: PXImage;
  Raw: TRawImage;
  Y: integer;
begin
  Result := False;
  if GrabDisplay = nil then GrabDisplay := XOpenDisplay(nil);
  if GrabDisplay = nil then Exit;
  Root := XDefaultRootWindow(GrabDisplay);
  // the server answers a rectangle that leaves the screen with an error
  if (Area.Left < 0) or (Area.Top < 0) or (Area.Right <= Area.Left) or (Area.Bottom <= Area.Top) or (Area.Right > XDisplayWidth(GrabDisplay, XDefaultScreen(GrabDisplay))) or
    (Area.Bottom > XDisplayHeight(GrabDisplay, XDefaultScreen(GrabDisplay))) then Exit;
  Image := XGetImage(GrabDisplay, Root, Area.Left, Area.Top, Area.Width, Area.Height, AllPlanes, ZPixmap);
  if Image = nil then Exit;
  try
    if (Image^.bits_per_pixel <> 32) or (Image^.byte_order <> LSBFirst) or (Image^.red_mask <> $FF0000) then Exit;
    Raw.Init;
    Raw.Description.Init_BPP32_B8G8R8_BIO_TTB(Area.Width, Area.Height);
    Raw.CreateData(False);
    for Y := 0 to Area.Height - 1 do
      Move((Image^.Data + Y * Image^.bytes_per_line)^, (Raw.Data + PtrUInt(Y) * Raw.Description.BytesPerLine)^, Area.Width * 4);
    Destination.LoadFromRawImage(Raw, True);
    Result := True;
  finally
    XDestroyImage(Image);
  end;
end;

function PortalScreenshot(Destination: TBitmap; out Message: string): boolean;
var
  Connection: PDBusConnection;
  Call: PDBusMessage;
  Args, Options: DBusMessageIter;
  Parent: PChar;
  URI, FileName: string;
  Picture: TPicture;
begin
  Result := False;
  Message := 'The desktop portal is not available.';
  Connection := PortalConnect;
  if Connection = nil then Exit;
  try
    // Screenshot(parent window, options); the answer holds the picture's address
    Call := dbus_message_new_method_call(PortalName, PortalPath, 'org.freedesktop.portal.Screenshot', 'Screenshot');
    if Call = nil then Exit;
    Parent := '';
    dbus_message_iter_init_append(Call, @Args);
    dbus_message_iter_append_basic(@Args, DBUS_TYPE_STRING, @Parent);
    dbus_message_iter_open_container(@Args, DBUS_TYPE_ARRAY, '{sv}', @Options);
    dbus_message_iter_close_container(@Args, @Options);
    Message := 'The desktop refused the screenshot, or did not answer.';
    if not PortalAsk(Connection, Call, 60000, 'uri', URI) then Exit;

    // The portal wrote the picture to a file of its own for us; it is ours to remove.
    if not URIToFilename(URI, FileName) then Exit;
    Picture := TPicture.Create;
    try
      try
        Picture.LoadFromFile(FileName);
        Destination.Assign(Picture.Graphic);
        Result := True;
        Message := '';
      except
        on E: Exception do Message := E.Message;
      end;
    finally
      Picture.Free;
      DeleteFile(FileName);
    end;
  finally
    PortalClose(Connection);
  end;
end;

finalization
  if GrabDisplay <> nil then XCloseDisplay(GrabDisplay);
end.
