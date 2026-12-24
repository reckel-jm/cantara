unit Present;

{$mode objfpc}{$H+}

interface

uses
  Classes, LCLType, SysUtils, FileUtil, Forms, Controls, Graphics, Dialogs, StdCtrls,
  Types, Themes, LCLTranslator, LCLIntf, ExtCtrls, Lyrics,
  IntfGraphics, Menus,
  fpImage, StrUtils, Slides,
  Math,
  PresentationCanvas, bgrabitmap, BGRABitmapTypes, presentationcontroller;

type

  THackWinControl = class(TWinControl);

  { TfrmPresent }

  TfrmPresent = class(TForm)
    imageShower: TImage;
    ManipulatedBitmap: TBitmap;
    MenuItemQuitPresentation: TMenuItem;
    MenuItemMoveToScreen: TMenuItem;
    MenuItemToggleFullScreen: TMenuItem;
    PresentationMenu: TPopupMenu;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormHide(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure FormResize(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure imageShowerClick(Sender: TObject);
    procedure MenuItemMoveToScreenClick(Sender: TObject);
    procedure MenuItemQuitPresentationClick(Sender: TObject);
    procedure MenuItemToggleFullScreenClick(Sender: TObject);
    procedure showItem(index: Integer);
    procedure SwitchFullScreen;
    procedure SwitchFullScreen(WantFullScreen: Boolean);
  private
    { private declarations }
    ConnectedController: IPresentationController;
    FadePreviousBitmap: TBGRABitmap;
    FadeNextBitmap: TBGRABitmap;
    FadeBlendBitmap: TBGRABitmap;
    FadeStep: Integer;
    FadeTimer: TTimer;
    procedure OnFadeTimer(Sender: TObject);
    function getCurrentSong: lyrics.TSong;
  public
    { public declarations }
    OriginalBounds: TRect;
    OriginalWindowState: TWindowState;
    ScreenBounds: TRect;
    SlideList: TSlideList;
    cur: Integer; //The current Index of the String List which is shown
    FullScreen: Boolean;
    BlackScreenActive: Boolean;
    PresentationCanvas: TPresentationCanvasHandler;
    SlideBitmap: TBGRABitmap;
    procedure GoPrevious;
    procedure GoNext;
    procedure ToggleBlack;
    procedure Refresh;
    procedure ShowFirst;
  end;

{ We need to overload in here with Word, so it can be used to determine if a pressed key is in one
of the constant arrays defined below. }
operator In (const AWord: Word; const AArray: array of Word): Boolean; inline;

const
  FADE_STEPS          = 10;  { fixed number of blend frames per transition }
  FADE_DEFAULT_INTERVAL_MS = 30;  { fallback interval when duration is not yet configured }

  { Here we define the list of keys which can be used to move to the next slide (GoRightKeys), go to the previous slide (GoLeftKeys,
  toggle fullscreen (ToggleFullscreenKeys) or quit the presentation (EscapeKeys). }
  GoRightKeys: array[0..6] of Word =
    (VK_RIGHT, VK_DOWN, VK_SPACE, VK_RETURN, VK_MEDIA_NEXT_TRACK,
    VK_BROWSER_FORWARD, VK_NEXT);
  GoLeftKeys: array[0..4] of Word =
    (VK_LEFT, VK_UP, VK_MEDIA_PREV_TRACK, VK_BROWSER_BACK, VK_PRIOR);
  ToggleFullscreenKeys: array[0..1] of Word = (VK_F11, VK_F5);
  EscapeKeys: array of Word = (VK_Escape);
  BlackKeys: array[0..1] of Word = (VK_B, VK_OEM_PERIOD);

var
  frmPresent: TfrmPresent;

implementation

uses
  SongSelection, Settings;
  {$R *.lfm}

operator In (const AWord: Word; const AArray: array of Word): Boolean; inline;
var
  Item: Word;
begin
  for Item In AArray do
    if Item = AWord then
      Exit(True);
  Result := False;
end;

{ TfrmPresent }

procedure TfrmPresent.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if key In BlackKeys then ToggleBlack
  else if BlackScreenActive then
  begin
    // Any navigation key also exits black screen
    if key In GoRightKeys then GoNext
    else if key In GoLeftKeys then GoPrevious
    else if key In ToggleFullscreenKeys then SwitchFullscreen()
    else if key In EscapeKeys then self.Hide;
  end
  else if key In GoRightKeys then
    GoNext
  else if key In GoLeftKeys then GoPrevious
  else if key In ToggleFullscreenKeys then SwitchFullscreen()
  else if key In EscapeKeys then self.Hide;
end;

{ Navigating (keys, console buttons, click on the presentation) always ends the
  black screen. Redraws (resize, full screen) keep it, see showItem. }
procedure TfrmPresent.GoNext;
var
  WasBlack: Boolean;
begin
  if not Assigned(SlideList) then Exit;
  WasBlack := BlackScreenActive;
  BlackScreenActive := False;
  if (cur < self.SlideList.Count - 1) then
  begin
    Inc(cur);
    ShowItem(cur);
  end
  else if WasBlack then
    ShowItem(cur); // at the end: restore the current slide
end;

procedure TfrmPresent.GoPrevious;
var
  WasBlack: Boolean;
begin
  if not Assigned(SlideList) then Exit;
  WasBlack := BlackScreenActive;
  BlackScreenActive := False;
  if (cur > 0) then
  begin
    Dec(cur);
    ShowItem(cur);
  end
  else if WasBlack then
    ShowItem(cur); // at the beginning: restore the current slide
end;

procedure TfrmPresent.ToggleBlack;
var
  BlackBitmap: TBGRABitmap;
  CanFade: Boolean;
begin
  if BlackScreenActive then
  begin
    // Restore the current slide
    BlackScreenActive := False;
    ShowItem(cur);
  end
  else
  begin
    // Go to black
    BlackScreenActive := True;

    // If a fade is already running, snap to its target first
    if FadeTimer.Enabled then
    begin
      FadeTimer.Enabled := False;
      FadeStep := 0;
      FadePreviousBitmap.SetSize(FadeNextBitmap.Width, FadeNextBitmap.Height);
      FadePreviousBitmap.Assign(FadeNextBitmap);
    end;

    CanFade := PresentationCanvas.PresentationStyleSettings.FadeTransition
               and (FadePreviousBitmap.Width = Self.Width)
               and (FadePreviousBitmap.Height = Self.Height)
               and (Self.Width > 0) and (Self.Height > 0);

    BlackBitmap := TBGRABitmap.Create(Self.Width, Self.Height, clBlack);
    try
      if CanFade then
      begin
        FadeNextBitmap.SetSize(Self.Width, Self.Height);
        FadeBlendBitmap.SetSize(Self.Width, Self.Height);
        FadeNextBitmap.Assign(BlackBitmap);
        FadeTimer.Interval := Max(1,
          PresentationCanvas.PresentationStyleSettings.FadeDurationMs div FADE_STEPS);
        FadeTimer.Enabled := True;
      end
      else
      begin
        BlackBitmap.InvalidateBitmap;
        ImageShower.Picture.Bitmap.Assign(BlackBitmap.Bitmap);
        FadePreviousBitmap.SetSize(Self.Width, Self.Height);
        FadePreviousBitmap.Assign(BlackBitmap);
        ConnectedController.ReloadPresentationImage;
      end;
    finally
      BlackBitmap.Free;
    end;
  end;
end;

procedure TfrmPresent.FormResize(Sender: TObject);
begin
  if FadeTimer.Enabled then
  begin
    FadeTimer.Enabled := False;
    FadeStep := 0;
  end;
  PresentationCanvas.Width := self.Width;
  PresentationCanvas.Height := self.Height;
  PresentationCanvas.ResizeBackgroundBitmap;
  showItem(cur);
end;

procedure TfrmPresent.FormShow(Sender: TObject);
begin
  if frmSettings.GetHideCursorInPresentation then
  begin
    Self.Cursor := crNone;
    imageShower.Cursor := crNone;
  end;
  PresentationCanvas.LoadBackgroundBitmap;
  if SlideList.Count > 0 then showItem(0)
  else
    self.Hide;
  Refresh;
end;

procedure TfrmPresent.imageShowerClick(Sender: TObject);
begin
  self.GoNext;
end;

procedure TfrmPresent.MenuItemMoveToScreenClick(Sender: TObject);
var
  ActiveMonitor: TMonitor;
  i, ActiveMonitorIndex, MoveToMonitorIndex: Integer;
  FullScreenWasActive: Boolean;
  BeforeWindowState: TWindowState;
begin
  Screen.UpdateMonitors;
  if Screen.MonitorCount <= 1 then Exit;

  BeforeWindowState := Self.WindowState;

  ActiveMonitor := Screen.MonitorFromWindow(Self.Handle);
  ActiveMonitorIndex := 0;

  for i := 0 to Screen.MonitorCount -1 do
  begin
    if ActiveMonitor = Screen.Monitors[i] then
    begin
      ActiveMonitorIndex := i;
      Break;
    end;
  end;

  if ActiveMonitorIndex < Screen.MonitorCount-1 then
    MoveToMonitorIndex := ActiveMonitorIndex + 1
  else MoveToMonitorIndex := 0;

  FullScreenWasActive := Self.FullScreen;

  if Self.FullScreen then
  begin
    Self.SwitchFullScreen(False);
    Application.ProcessMessages;
  end;
  Self.Left:=Screen.Monitors[MoveToMonitorIndex].Left;
  Self.Top:=Screen.Monitors[MoveToMonitorIndex].Top;
  Self.Refresh;
  Self.Invalidate;
  Application.ProcessMessages;

  If FullScreenWasActive then
  begin
    Self.SwitchFullScreen(True);
    Application.ProcessMessages;
  end else
    Self.WindowState := BeforeWindowState;
end;

procedure TfrmPresent.MenuItemQuitPresentationClick(Sender: TObject);
begin
  Self.Hide;
end;

procedure TfrmPresent.MenuItemToggleFullScreenClick(Sender: TObject);
begin
  Self.SwitchFullscreen;
end;

procedure TfrmPresent.showItem(index: Integer);
var
  CanFade: Boolean;
begin
  { The slide list may be empty (or not available) e.g. when the form gets
    resized or shown before a presentation has been loaded. }
  if (not Assigned(SlideList)) or (index < 0) or (index >= SlideList.Count) then
    Exit;
  { While the black screen is active (e.g. after a resize or toggling the full
    screen mode), we must not show the slide again. We only remember the position. }
  if BlackScreenActive then
  begin
    cur := index;
    BlackScreenActive := False;
    ToggleBlack;
    Exit;
  end;
  // If a fade is already running, snap to its target and use that as the new baseline
  if FadeTimer.Enabled then
  begin
    FadeTimer.Enabled := False;
    FadeStep := 0;
    FadePreviousBitmap.SetSize(FadeNextBitmap.Width, FadeNextBitmap.Height);
    FadePreviousBitmap.Assign(FadeNextBitmap);
  end;

  cur := index;

  CanFade := PresentationCanvas.PresentationStyleSettings.FadeTransition
             and (FadePreviousBitmap.Width  = Self.Width)
             and (FadePreviousBitmap.Height = Self.Height)
             and (Self.Width > 0) and (Self.Height > 0);

  if CanFade then
  begin
    SlideBitmap := PresentationCanvas.PaintSlide(SlideList.Items[cur]);
    FadeNextBitmap.SetSize(Self.Width, Self.Height);
    FadeBlendBitmap.SetSize(Self.Width, Self.Height);
    FadeNextBitmap.Assign(SlideBitmap);
    FadeTimer.Interval := Max(1,
      PresentationCanvas.PresentationStyleSettings.FadeDurationMs div FADE_STEPS);
    FadeTimer.Enabled := True;
  end
  else
  begin
    SlideBitmap := PresentationCanvas.PaintSlide(SlideList.Items[cur]);
    SlideBitmap.InvalidateBitmap;
    ImageShower.Picture.Bitmap.Assign(SlideBitmap.Bitmap);
    if (Self.Width > 0) and (Self.Height > 0) then
    begin
      FadePreviousBitmap.SetSize(Self.Width, Self.Height);
      FadePreviousBitmap.Assign(SlideBitmap);
    end;
    ConnectedController.ReloadPresentationImage;
  end;
end;

procedure TfrmPresent.FormCreate(Sender: TObject);
begin
  cur := 0;
  FullScreen := False;
  BlackScreenActive := False;
  self.WindowState := wsMaximized;
  PresentationCanvas := TPresentationCanvasHandler.Create;
  self.SlideList := TSlideLIst.Create(True);

  Self.ConnectedController := frmSongs;

  FadePreviousBitmap := TBGRABitmap.Create;
  FadeNextBitmap     := TBGRABitmap.Create;
  FadeBlendBitmap    := TBGRABitmap.Create;
  FadeStep := 0;
  FadeTimer := TTimer.Create(Self);
  FadeTimer.Enabled  := False;
  FadeTimer.Interval := FADE_DEFAULT_INTERVAL_MS;
  FadeTimer.OnTimer  := @OnFadeTimer;
end;

procedure TfrmPresent.FormDestroy(Sender: TObject);
begin
  if Assigned(FadeTimer) and FadeTimer.Enabled then FadeTimer.Enabled := False;
  FreeAndNil(SlideList);
  FreeAndNil(PresentationCanvas);
  FreeAndNil(FadePreviousBitmap);
  FreeAndNil(FadeNextBitmap);
  FreeAndNil(FadeBlendBitmap);
end;

procedure TfrmPresent.FormHide(Sender: TObject);
begin
  // FormHide also fires during form destruction (when inherited Destroy tears
  // down the window handle).  At that point FormDestroy has already freed
  // PresentationCanvas, SlideList, etc., so touching them would crash.
  if csDestroying in ComponentState then Exit;

  if Self.Cursor = crNone then
  begin
    Self.Cursor := crDefault;
    imageShower.Cursor := crDefault;
  end;
  BlackScreenActive := False;
  if Assigned(FadeTimer) and FadeTimer.Enabled then
  begin
    FadeTimer.Enabled := False;
    FadeStep := 0;
  end;
  if Owner <> frmSettings then
  begin
    // Stelle frmSongs wieder her
    frmSongs.PresentationHasBeenEnded;
    SongSelection.frmSongs.FormResize(self);
    SongSelection.frmSongs.KeyPreview := False;

    // Aktiviere Präsentations-Button, um Präsentation erneut starten zu können

    SongSelection.frmSongs.itemPresentation.Enabled := True;
    SongSelection.frmSongs.btnStartPresentation.Enabled := True;

    // Deaktiviere Vollbildschirm (falls noch möglich)

    SwitchFullScreen(False);
    frmSongs.UpdateControls;
  end;
  if (Assigned(SlideList)) And (self.Owner = frmSongs) then FreeAndNil(SlideList);
end;

procedure TfrmPresent.SwitchFullScreen;
{$if defined(WINDOWS)}
var c: Integer;
{$endif}
begin
  {$if defined(WINDOWS)}
  c := cur;
  if BorderStyle <> bsNone then begin
    // To full screen
    OriginalWindowState := WindowState;
    OriginalBounds := BoundsRect;
    BorderStyle := bsNone;
    BoundsRect := Screen.MonitorFromWindow(Handle).BoundsRect;
    Fullscreen := True;
  end else begin
    // From full screen
    BorderStyle := bsSizeable;
    if OriginalWindowState = wsMaximized then
      WindowState := wsMaximized
    else
      BoundsRect := OriginalBounds;
    Fullscreen := False;
  end;
  cur := c;
  ShowItem(cur);
  {$endif}
  {$if defined(LINUX)}
  if Fullscreen = False then begin
    // To full screen
    ShowWindow(Handle, SW_SHOWFULLSCREEN);
    Fullscreen := True;
  end else begin
    // From full screen
    ShowWindow(Handle, SW_SHOWMAXIMIZED);
    Fullscreen := False;
  end;
  {$endif}
  MenuItemToggleFullScreen.Checked:=Fullscreen;
end;

procedure TfrmPresent.SwitchFullScreen(WantFullScreen: Boolean);
{$if defined(WINDOWS)}
var c: Integer;
{$endif}
begin
  {$if defined(WINDOWS)}
  c := cur;
  if WantFullScreen = True then begin
    // To full screen
    OriginalWindowState := WindowState;
    OriginalBounds := BoundsRect;
    BorderStyle := bsNone;
    BoundsRect := Screen.MonitorFromWindow(Handle).BoundsRect;
    Fullscreen := True;
  end else begin
    // From full screen
    BorderStyle := bsSizeable;
    if OriginalWindowState = wsMaximized then
      WindowState := wsMaximized
    else
      BoundsRect := OriginalBounds;
    Fullscreen := False;
  end;
  cur := c;
  ShowItem(cur);
  {$endif}
  {$if defined(LINUX)}
  if WantFullScreen = True then begin
    // To full screen
    ShowWindow(Handle, SW_SHOWFULLSCREEN);
    Fullscreen := True;
  end else begin
    // From full screen
    ShowWindow(Handle, SW_SHOWMAXIMIZED);
    Fullscreen := False;
  end;
  {$endif}
  MenuItemToggleFullScreen.Checked:=Fullscreen;
end;

procedure TfrmPresent.Refresh;
begin
  ShowItem(cur);
end;

procedure TfrmPresent.ShowFirst;
begin
  cur := 0;
  Refresh;
end;

function TfrmPresent.getCurrentSong: lyrics.TSong;
begin
  if (not Assigned(SlideList)) or (cur < 0) or (cur >= SlideList.Count) then
    Exit(nil);
  Result := SlideList.Items[cur].Song;
end;

procedure TfrmPresent.OnFadeTimer(Sender: TObject);
var
  prevP, nextP, blendP: PBGRAPixel;
  x, y, t, invT: Integer;
begin
  Inc(FadeStep);
  t    := (FadeStep * 256) div FADE_STEPS;
  invT := 256 - t;

  for y := 0 to FadeBlendBitmap.Height - 1 do
  begin
    prevP  := FadePreviousBitmap.ScanLine[y];
    nextP  := FadeNextBitmap.ScanLine[y];
    blendP := FadeBlendBitmap.ScanLine[y];
    for x := 0 to FadeBlendBitmap.Width - 1 do
    begin
      blendP^.red   := (prevP^.red   * invT + nextP^.red   * t) shr 8;
      blendP^.green := (prevP^.green * invT + nextP^.green * t) shr 8;
      blendP^.blue  := (prevP^.blue  * invT + nextP^.blue  * t) shr 8;
      blendP^.alpha := 255;
      Inc(prevP); Inc(nextP); Inc(blendP);
    end;
  end;

  FadeBlendBitmap.InvalidateBitmap;
  ImageShower.Picture.Bitmap.Assign(FadeBlendBitmap.Bitmap);

  if FadeStep >= FADE_STEPS then
  begin
    FadeTimer.Enabled := False;
    FadeStep := 0;
    FadePreviousBitmap.SetSize(FadeNextBitmap.Width, FadeNextBitmap.Height);
    FadePreviousBitmap.Assign(FadeNextBitmap);
    ConnectedController.ReloadPresentationImage;
  end;
end;

end.
