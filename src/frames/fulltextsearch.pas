unit fulltextsearch;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, Dialogs, Lyrics, FGL,
  Types, LCLType, Graphics, Math, LazUTF8;

type

  TIndexEntry = class
  public
    Song: TSong;
    ContentIndex: String;
    TagIndex: String;
    RepoFileEntry: TRepoFile;
    destructor Destroy; override;
  end;

  TIndexList = specialize TFPGObjectList<TIndexEntry>;

  { TFrmFulltextsearch }

  TFrmFulltextsearch = class(TFrame)
    EditSearchTerm: TEdit;
    Content: TNotebook;
    EnterKeyword: TPage;
    LabalCreateIndex: TLabel;
    LabelEnterKeyword: TLabel;
    LabelEnterSearchTerm: TLabel;
    LabelNoItemsFound: TLabel;
    ListBoxResults: TListBox;
    LoadIndex: TPage;
    NoResult: TPage;
    SearchResults: TPage;
    procedure EditSearchTermChange(Sender: TObject);
    procedure ListBoxResultsDblClick(Sender: TObject);
    procedure ListBoxResultsDrawItem(Control: TWinControl; Index: Integer;
      ARect: TRect; State: TOwnerDrawState);
  private

  public
    IndexList: TIndexList;
    procedure CreateIndex;
    constructor Create(TheOwner: TComponent); override;
    destructor Destroy; override;
  end;

resourcestring
  StrSongTitle = 'Song Title';

const
  { Separates the song name from the content excerpt in the result list.
    A control character is used because song names and lyrics may contain
    any printable character (the former PathSeparator ':' broke the display). }
  RESULTSEPARATOR = #31;

implementation

{$R *.lfm}

uses
  SongSelection;

destructor TIndexEntry.Destroy;
begin
  { FreeInstance would only release the memory without calling the destructor,
    so the lists owned by the song would leak. }
  self.Song.Free;
  inherited;
end;

{ Translates a byte position of UTF8LowerCase(Original) into the byte position of
  the same character in Original. Lower casing keeps the number of characters
  (code points) in practically all cases, but not necessarily the byte length.
  The result is always a valid position (>= 1) inside Original. }
function LowerCasePosToOriginalPos(const Original: String;
  LowerCasePos: Integer): Integer;
var
  LowerCaseText: String;
  CodePointIndex, BytePos, CharLen: Integer;
begin
  LowerCaseText := UTF8LowerCase(Original);
  CodePointIndex := UTF8Length(Copy(LowerCaseText, 1, LowerCasePos - 1));
  BytePos := 1;
  while (CodePointIndex > 0) and (BytePos <= Length(Original)) do
  begin
    CharLen := UTF8CodepointSize(@Original[BytePos]);
    if CharLen < 1 then CharLen := 1;
    Inc(BytePos, CharLen);
    Dec(CodePointIndex);
  end;
  Result := Max(1, Min(BytePos, Length(Original)));
end;

procedure TFrmFulltextsearch.CreateIndex;
var
  TempSong: TSong;
  RepoEntry: TRepoFile;
  IndexEntry: TIndexEntry;
begin
  if Assigned(IndexList) then FreeAndNil(IndexList);
  IndexList := TIndexList.Create(True);
  // Iterate over all loaded songs
  for RepoEntry In Songselection.Repo do
  begin
    IndexEntry := TIndexEntry.Create;
    IndexEntry.RepoFileEntry:=RepoEntry;
    TempSong := TSong.Create;
    TempSong.importSongfile(RepoEntry.FilePath);
    IndexEntry.Song := TempSong;
    TempSong.output.Delimiter := Char(' ');
    IndexEntry.ContentIndex := Trim(TempSong.output.Text);
    IndexEntry.ContentIndex :=
      StringReplace(IndexEntry.ContentIndex, LineEnding, ' ', [rfReplaceAll]);
    IndexList.Add(IndexEntry);
  end;
  // Change to the Notebook page with the Listbox
  Content.PageIndex := 3;
end;

constructor TFrmFulltextsearch.Create(TheOwner: TComponent);
begin
  inherited Create(TheOwner);
  {$ifdef WINDOWS}
  self.ListBoxResults.Options:=[lboDrawFocusRect];
  {$endif}
end;

destructor TFrmFulltextsearch.Destroy;
begin
  if Assigned(IndexList) then FreeAndNil(IndexList);
  inherited Destroy;
end;

procedure TFrmFulltextsearch.EditSearchTermChange(Sender: TObject);
var
  i: Integer;
  SearchTerm, ContentString, AddedContent: String;
  PosInFileName, PosInContentIndex: Integer;
  ExcerptStart, ExcerptEnd: Integer;
begin
  SearchTerm := Trim(EditSearchTerm.Text);
  if SearchTerm = '' then
  begin
    Content.PageIndex := 3;
    Exit;
  end;
  ListboxResults.Clear;
  Content.PageIndex := 1;
  for i := 0 to IndexList.Count - 1 do
  begin
    ContentString := IndexList.Items[i].ContentIndex;
    { UTF8LowerCase is required to find e.g. "Ä" when searching for "ä" }
    PosInFileName := Pos(UTF8LowerCase(SearchTerm),
      UTF8LowerCase(IndexList.Items[i].Song.FileNameWithoutEnding));
    PosInContentIndex := Pos(UTF8LowerCase(SearchTerm), UTF8LowerCase(ContentString));
    { The position belongs to the lower case variant, whose byte length may differ
      from the original. Translate it back to a byte position in the original. }
    if PosInContentIndex > 0 then
      PosInContentIndex := LowerCasePosToOriginalPos(ContentString,
        PosInContentIndex);
    if (PosInFileName > 0) Or (PosInContentIndex > 0) then
    begin
      AddedContent := IndexList.Items[i].Song.FileNameWithoutEnding;
      AddedContent += RESULTSEPARATOR;
      ContentString := IndexList.Items[i].ContentIndex;
      if PosInContentIndex > 0 then
      begin
        { Show up to 70 bytes of context before and after the match, but never
          cut through a multi byte UTF-8 character. }
        ExcerptStart := Max(1, PosInContentIndex - 70);
        while (ExcerptStart > 1) and
          ((Ord(ContentString[ExcerptStart]) and $C0) = $80) do
          Dec(ExcerptStart);
        ExcerptEnd := Min(Length(ContentString),
          PosInContentIndex + Length(SearchTerm) + 70);
        while (ExcerptEnd < Length(ContentString)) and
          ((Ord(ContentString[ExcerptEnd + 1]) and $C0) = $80) do
          Inc(ExcerptEnd);
        AddedContent += Copy(ContentString, ExcerptStart,
          ExcerptEnd - ExcerptStart + 1);
      end
      else if PosInFileName > 0 then
        AddedContent += StrSongTitle;
      ListBoxResults.AddItem(AddedContent, IndexList[i].RepoFileEntry);
    end;
  end;
  if ListBoxResults.Count = 0 then Content.PageIndex := 2;
end;

procedure TFrmFulltextsearch.ListBoxResultsDblClick(Sender: TObject);
var
  { The song which has been selected in the search }
  SelectedSongName: String;
begin
  if (ListBoxResults.ItemIndex < 0) or
    (ListBoxResults.Items.Objects[ListBoxResults.ItemIndex] = nil) then Exit;
  SelectedSongName := TRepoFile(ListBoxResults.Items.Objects[ListBoxResults.ItemIndex]).Name;

  if frmSongs.ProgramMode = TProgramMode.ModeSelection then
    frmSongs.lbxSselected.AddItem(SelectedSongName, ListBoxResults.Items.Objects[ListBoxResults.ItemIndex])
  else if frmSongs.ProgramMode = TProgramMode.ModeMultiscreenPresentation then
  begin
    if frmSongs.lbxSSelected.Items.IndexOf(SelectedSongName) > -1 then
    begin
      frmSongs.lbxSselected.ItemIndex:=frmSongs.lbxSSelected.Items.IndexOf(SelectedSongName);
      frmSongs.lbxSselected.OnClick(self);
    end;
  end;
end;

procedure TFrmFulltextsearch.ListBoxResultsDrawItem(Control: TWinControl;
  Index: Integer; ARect: TRect; State: TOwnerDrawState);
var
  aColor: TColor;
  FontBaseHeight: Integer;
  StringParts: TStringArray;
begin
  ARect.Height := ListBoxResults.ItemHeight;
  if odSelected In State then
  begin
    aColor := clActiveCaption;
    ListBoxResults.Canvas.Font.Color := clCaptionText;
  end
  else
  begin
    aColor := clDefault;
    ListBoxResults.Canvas.Font.Color := clWindowText;
  end;
  FontBaseHeight := abs(GetFontData(Font.Reference.Handle).Height);
  ListBoxResults.Canvas.Brush.Color := aColor;
  ListBoxResults.Canvas.FillRect(aRect);
  ListBoxResults.Canvas.Brush.Color := ListBoxResults.Canvas.Font.Color;
  ListBoxResults.Canvas.Font.Bold := True;
  ListBoxResults.Canvas.Font.Underline := True;
  with ListBoxResults.Canvas.TextStyle do
  begin
    Alignment := taCenter;
    Layout := tlTop;
    SingleLine := True;
    WordBreak := False;
    Opaque := False;
  end;
  // Now we split the strings into the two parts
  StringParts := ListBoxResults.Items[Index].Split(RESULTSEPARATOR);
  if Length(StringParts) = 0 then Exit;
  ListBoxResults.Canvas.TextRect(ARect, 2, ARect.Top + 2, StringParts[0]);
  if length(StringParts) > 1 then
  begin
    ListBoxResults.Canvas.Font.Bold := False;
    ListBoxResults.Canvas.Font.Underline := False;
    ListBoxResults.Canvas.TextRect(ARect, 2, ARect.Top + 2 +
      Round(FontBaseHeight * 1.33),
      StringParts[1]);
  end;
end;

end.
