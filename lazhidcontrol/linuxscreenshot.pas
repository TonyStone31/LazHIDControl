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
  repeat many times a second on large monitors. Under a compositor the
  windows in the rectangle are read from their own pictures, see
  PaintWindows. False when the rectangle is not all on the screen or the
  pixels are not plain 32-bit ones; the caller then takes the widgetset's
  road. }
function XScreenArea(const Area: TRect; Destination: TBitmap): boolean;

implementation

uses SysUtils, Types, ctypes, dynlibs, URIParser, dbus, LinuxPortal, GraphType, x, xlib, xutil;

type
  TNameWindowPixmap = function(Display: PDisplay; Window: TWindow): TPixmap; cdecl;
  // FPC 3.2 has no unit for the SHAPE extension
  TShapeQueryExtents = function(Display: PDisplay; Window: TWindow; BoundingShaped, XBounding, YBounding: Pcint; WidthBounding, HeightBounding: Pcuint;
    ClipShaped, XClip, YClip: Pcint; WidthClip, HeightClip: Pcuint): cint; cdecl;

var
  // one connection, kept; opening one per picture would cost more than the picture
  GrabDisplay: PDisplay;
  CompositeLibrary, ShapeLibrary: TLibHandle;
  NameWindowPixmap: TNameWindowPixmap;
  // nil on a server without shaped windows
  ShapeQueryExtents: TShapeQueryExtents;
  OlderErrorHandler: TXErrorHandler;

{ A window can close between being listed and being read. Xlib's own handler
  ends the program on that; here the read just returns nothing. }
function SkipGrabError(Display: PDisplay; Event: PXErrorEvent): cint; cdecl;
begin
  Result := 0;
  if (Display <> GrabDisplay) and Assigned(OlderErrorHandler) then Result := OlderErrorHandler(Display, Event);
end;

function OpenGrabDisplay: boolean;
var
  First, Event, Error: cint;
begin
  if GrabDisplay <> nil then Exit(True);
  GrabDisplay := XOpenDisplay(nil);
  if GrabDisplay = nil then Exit(False);
  Result := True;
  OlderErrorHandler := XSetErrorHandler(@SkipGrabError);
  if not XQueryExtension(GrabDisplay, 'Composite', @First, @Event, @Error) then Exit;
  if XQueryExtension(GrabDisplay, 'SHAPE', @First, @Event, @Error) then
  begin
    ShapeLibrary := LoadLibrary('libXext.so.6');
    if ShapeLibrary <> NilHandle then ShapeQueryExtents := TShapeQueryExtents(GetProcedureAddress(ShapeLibrary, 'XShapeQueryExtents'));
    // shaped windows could not be told from others, so the root picture has to do
    if not Assigned(ShapeQueryExtents) then Exit;
  end;
  CompositeLibrary := LoadLibrary('libXcomposite.so.1');
  if CompositeLibrary <> NilHandle then NameWindowPixmap := TNameWindowPixmap(GetProcedureAddress(CompositeLibrary, 'XCompositeNameWindowPixmap'));
end;

{ A compositing manager draws the screen through a chain of buffers, and on
  some drivers a read of the root window now and then returns an older
  buffer of the chain: for one picture a window shows what it showed before,
  or what was behind it. Each window's own picture has no such chain. So the
  opaque pixels of every window in the rectangle are copied over the root
  picture, lowest window first. What the compositor adds itself (shadows,
  rounded frame corners, its panels) stays as the root picture has it. }
procedure PaintWindows(const Area: TRect; Pixels: pbyte; Stride: integer);
const
  // a frame's corners are rounded by the compositor, not in the window's picture
  Corner = 12;
var
  Root, Parent: TWindow;
  Children: PWindow;
  Count: cuint;
  Attributes: TXWindowAttributes;
  Whole, Part: TRect;
  Picture: TPixmap;
  Image: PXImage;
  I, X, Y, FromLeft, FromRight, First, Last: integer;
  Source, Target: plongword;
  Bounding, Clipping: cint;
  ShapeX, ShapeY, ClipX, ClipY: cint;
  ShapeWidth, ShapeHeight, ClipWidth, ClipHeight: cuint;
begin
  if not Assigned(NameWindowPixmap) then Exit;
  // without a compositing manager windows have no pictures of their own
  if XGetSelectionOwner(GrabDisplay, XInternAtom(GrabDisplay, PChar('_NET_WM_CM_S' + IntToStr(XDefaultScreen(GrabDisplay))), False)) = None then Exit;
  Children := nil;
  if XQueryTree(GrabDisplay, XDefaultRootWindow(GrabDisplay), @Root, @Parent, @Children, @Count) = 0 then Exit;
  if Children = nil then Exit;
  try
    for I := 0 to integer(Count) - 1 do
    begin
      if XGetWindowAttributes(GrabDisplay, Children[I], @Attributes) = 0 then Continue;
      with Attributes do
      begin
        if (map_state <> IsViewable) or (c_class <> InputOutput) or ((depth <> 24) and (depth <> 32)) then Continue;
        // the picture includes the window's border
        Whole := Bounds(x, y, Width + 2 * border_width, Height + 2 * border_width);
      end;
      if not IntersectRect(Part, Whole, Area) then Continue;
      // outside its shape a shaped window's picture holds nothing meant to be seen
      Bounding := 0;
      if Assigned(ShapeQueryExtents) then ShapeQueryExtents(GrabDisplay, Children[I], @Bounding, @ShapeX, @ShapeY, @ShapeWidth, @ShapeHeight,
          @Clipping, @ClipX, @ClipY, @ClipWidth, @ClipHeight);
      if Bounding <> 0 then Continue;
      Picture := NameWindowPixmap(GrabDisplay, Children[I]);
      Image := XGetImage(GrabDisplay, Picture, Part.Left - Whole.Left, Part.Top - Whole.Top, Part.Width, Part.Height, AllPlanes, ZPixmap);
      XFreePixmap(GrabDisplay, Picture);
      if Image = nil then Continue;
      try
        if (Image^.bits_per_pixel <> 32) or (Image^.byte_order <> LSBFirst) then Continue;
        for Y := 0 to Part.Height - 1 do
        begin
          Source := plongword(Image^.Data + Y * Image^.bytes_per_line);
          Target := plongword(Pixels + PtrUInt(Part.Top - Area.Top + Y) * Stride + (Part.Left - Area.Left) * 4);
          First := 0;
          Last := Part.Width - 1;
          if (Part.Top + Y < Whole.Top + Corner) or (Part.Top + Y >= Whole.Bottom - Corner) then
          begin
            FromLeft := Whole.Left + Corner - Part.Left;
            FromRight := Whole.Right - Corner - Part.Left;
            if FromLeft > First then First := FromLeft;
            if FromRight - 1 < Last then Last := FromRight - 1;
          end;
          if First > Last then Continue;
          if Attributes.depth = 24 then Move(Source[First], Target[First], (Last - First + 1) * 4)
          else
            // see-through pixels are already blended in the root picture
            for X := First to Last do
              if Source[X] shr 24 = $FF then Target[X] := Source[X];
        end;
      finally
        XDestroyImage(Image);
      end;
    end;
  finally
    XFree(Children);
  end;
end;

function XScreenArea(const Area: TRect; Destination: TBitmap): boolean;
var
  Root: TWindow;
  Image: PXImage;
  Raw: TRawImage;
  Y: integer;
begin
  Result := False;
  if not OpenGrabDisplay then Exit;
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
    PaintWindows(Area, Raw.Data, Raw.Description.BytesPerLine);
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
  if CompositeLibrary <> NilHandle then UnloadLibrary(CompositeLibrary);
  if ShapeLibrary <> NilHandle then UnloadLibrary(ShapeLibrary);
end.
