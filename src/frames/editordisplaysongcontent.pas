unit editordisplaysongcontent;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, Menus, Lyrics,
  Settings, ComCtrls, Dialogs, SynEdit, SynCompletion, SynMacroRecorder,
  SynPluginSyncroEdit, SynHighlighterAny, Types, LCLType,
  SynEditTypes;

type

  { TfrmDisplaySongContent }

  TfrmDisplaySongContent = class(TFrame)
    btnConvertCCLIFileToSongFormat: TButton;
    btnCopy: TButton;
    btnArchivate: TButton;
    btnClose: TButton;
    btnRename: TButton;
    btnSave: TButton;
    labelCCLIImportHint: TLabel;
    lblSongNameContent: TLabel;
    lblSongName: TLabel;
    ccliimporthint: TPanel;
    memoCode: TSynEdit;
    Save: TMenuItem;
    menuSong: TMenuItem;
    SynSongFormatHighlighter: TSynAnySyn;
    procedure btnArchivateClick(Sender: TObject);
    procedure btnCopyClick(Sender: TObject);
    procedure btnRenameClick(Sender: TObject);
    procedure btnSaveClick(Sender: TObject);
    constructor Create(AOwner: TComponent); override;
    procedure btnCloseClick(Sender: TObject);
    procedure btnConvertCCLIFileToSongFormatClick(Sender: TObject);
    procedure lblSongNameContentDblClick(Sender: TObject);
    procedure memoCodeKeyPress(Sender: TObject; var Key: Char);
    procedure memoCodePaste(Sender: TObject; var AText: String;
      var AMode: TSynSelectionMode; ALogStartPos: TPoint;
      var AnAction: TSynCopyPasteAction);
    //  procedure lblSongNameContentDblClick(Sender: TObject);
  private
    { True while the content is loaded from a file, so it is not marked as changed }
    FLoading: Boolean;
    procedure markAsChanged(FileHasChanged: Boolean);
    procedure memoCodeChange(Sender: TObject);
  public
    openFile: TRepoFile;
    openFilePath: String;
    hasChanged: Boolean;
    procedure loadFile(repofile: TRepoFile);
    procedure saveFile;
    function RenameSongFile(newName: String): Boolean;
    //property OnFileChanged: TNotifyEvent read hasChanged write hasChanged;
  end;

resourcestring
  strFileCanNotBeRenamed =
    'The File can not be renamed. Make sure that you have the permissions to write to the song repository!';
  strErrorCCLIToSong =
    'The file can not be converted. Make sure that you have the permissions to write to the song repository!';
  StrEditSongNameCaption = 'Edit Song Name';
  StrEditSongNameContent = 'Please enter the new song name: ';

const
  ArchiveFolderName: String = 'archive';

implementation

uses
  songeditor, textfilehandler;

function CodePointToUTF8(const ACodePoint: Cardinal): UTF8String;
begin
  if ACodePoint > $10FFFF then
    Exit('');
  if ACodePoint <= $7F then
  begin
    SetLength(Result, 1);
    Result[1] := Char(ACodePoint);
  end
  else if ACodePoint <= $7FF then
  begin
    SetLength(Result, 2);
    Result[1] := Char($C0 or (ACodePoint shr 6));
    Result[2] := Char($80 or (ACodePoint and $3F));
  end
  else if ACodePoint <= $FFFF then
  begin
    SetLength(Result, 3);
    Result[1] := Char($E0 or (ACodePoint shr 12));
    Result[2] := Char($80 or ((ACodePoint shr 6) and $3F));
    Result[3] := Char($80 or (ACodePoint and $3F));
  end
  else
  begin
    SetLength(Result, 4);
    Result[1] := Char($F0 or (ACodePoint shr 18));
    Result[2] := Char($80 or ((ACodePoint shr 12) and $3F));
    Result[3] := Char($80 or ((ACodePoint shr 6) and $3F));
    Result[4] := Char($80 or (ACodePoint and $3F));
  end;
end;

function DecodeEscapedUnicodeSequences(const AText: String): String;
var
  i, Parsed: Integer;
  CodePoint, LowCodePoint: Cardinal;
  HexCode, LowHexCode: String;
begin
  Result := '';
  i := 1;
  while i <= Length(AText) do
  begin
    if AText[i] = '\' then
    begin
      if i + 5 <= Length(AText) then
      begin
        if (AText[i + 1] = 'u') or (AText[i + 1] = 'U') then
        begin
          HexCode := Copy(AText, i + 2, 4);
          if TryStrToInt('$' + HexCode, Parsed) then
          begin
            CodePoint := Cardinal(Parsed);
            if (CodePoint >= $D800) and (CodePoint <= $DBFF) then
            begin
              if i + 11 <= Length(AText) then
              begin
                if AText[i + 6] = '\' then
                begin
                  if (AText[i + 7] = 'u') or (AText[i + 7] = 'U') then
                  begin
                    LowHexCode := Copy(AText, i + 8, 4);
                    if TryStrToInt('$' + LowHexCode, Parsed) then
                    begin
                      LowCodePoint := Cardinal(Parsed);
                      if (LowCodePoint >= $DC00) and (LowCodePoint <= $DFFF) then
                      begin
                        CodePoint := ((CodePoint - $D800) * $400) +
                          (LowCodePoint - $DC00) + $10000;
                        Result := Result + String(CodePointToUTF8(CodePoint));
                        Inc(i, 12);
                        Continue;
                      end;
                    end;
                  end;
                end;
              end;
            end;
            if (CodePoint >= $D800) and (CodePoint <= $DFFF) then
            begin
              Result := Result + Copy(AText, i, 6);
              Inc(i, 6);
              Continue;
            end;
            Result := Result + String(CodePointToUTF8(CodePoint));
            Inc(i, 6);
            Continue;
          end;
        end;
      end;
    end;
    Result := Result + AText[i];
    Inc(i);
  end;
end;

  {$R *.lfm}

  { TfrmDisplaySongContent }

constructor TfrmDisplaySongContent.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  self.hasChanged := False; // dont run markAsChanged as it may cause exceptions
  FLoading := False;
  { OnKeyPress does not fire for every modification (e.g. Delete key, cutting or
    pasting via the menu), so unsaved changes could get lost without a warning. }
  memoCode.OnChange := @memoCodeChange;
end;

procedure TfrmDisplaySongContent.memoCodeChange(Sender: TObject);
begin
  if FLoading or (openFile = nil) then Exit;
  if not hasChanged then
    self.markAsChanged(True);
end;

procedure TfrmDisplaySongContent.btnArchivateClick(Sender: TObject);
begin
  frmSongEdit.ArchivateCurrentTab;
end;

procedure TfrmDisplaySongContent.btnCopyClick(Sender: TObject);
begin
  frmSongEdit.CopyCurrentTab(openfile.Name);
end;

procedure TfrmDisplaySongContent.btnRenameClick(Sender: TObject);
begin
  lblSongNameContentDblClick(btnRename);
end;

procedure TfrmDisplaySongContent.btnSaveClick(Sender: TObject);
begin
  frmSongEdit.menuItemSaveClick(btnSave);
end;

procedure TfrmDisplaySongContent.btnConvertCCLIFileToSongFormatClick(Sender: TObject);
var
  song: TSong;
  SongFilePath: String;
begin
  SongFilePath := frmSettings.edtRepoPath.Text + PathDelim + openfile.Name + '.song';
  { Never overwrite an existing song or an already archived file silently }
  if FileExists(SongFilePath) or FileExists(frmSettings.edtRepoPath.Text +
    PathDelim + ArchiveFolderName + PathDelim + openfile.FileName) then
  begin
    ShowMessage(strErrorCCLIToSong);
    Exit;
  end;
  song := TSong.Create;
  try
    song.importSongfile(openFile.FilePath);
    song.exportAsSongFile(SongFilePath);
  finally
    song.Free;
  end;
  // move the old file to the ccli/-subfulder. If it does not exist, create it
  try
    if DirectoryExists(frmSettings.edtRepoPath.Text + PathDelim +
      ArchiveFolderName) = False then
      CreateDir(frmSettings.edtRepoPath.Text + PathDelim + ArchiveFolderName);
    { Keep the original file name (the CCLI file might be a .txt file) }
    if Not RenameFile(openFile.FilePath, frmSettings.edtRepoPath.Text +
      PathDelim + ArchiveFolderName + PathDelim + openfile.FileName) then
      // move ccli file to subfolder
      ShowMessage(strErrorCCLIToSong);
    openfile.FileExtension := '.song';
    openfile.FileName := openfile.Name + openFile.FileExtension;
    openfile.FilePath := SongFilePath;
    LoadFile(openfile);
    frmSongEdit.loadRepoIntoSongListbox;
    markaschanged(False);
  except
    ShowMessage(strErrorCCLIToSong);
  end;
end;

procedure TfrmDisplaySongContent.btnCloseClick(Sender: TObject);
begin
  frmSongEdit.CloseCurrentTab;
end;

procedure TfrmDisplaySongContent.lblSongNameContentDblClick(Sender: TObject);
var
  NewSongName: String;
  InputQueryOK: Boolean;
begin
  NewSongName := OpenFile.Name;
  InputQueryOK := InputQuery(StrEditSongNameCaption, StrEditSongNameContent,
    NewSongName);
  if Not InputQueryOK then Exit;
  if RenameSongFile(NewSongName) then
    lblSongNameContent.Caption := NewSongName;
end;

procedure TfrmDisplaySongContent.memoCodeKeyPress(Sender: TObject; var Key: Char);
begin
  self.markAsChanged(True);
end;

procedure TfrmDisplaySongContent.memoCodePaste(Sender: TObject;
  var AText: String; var AMode: TSynSelectionMode; ALogStartPos: TPoint;
  var AnAction: TSynCopyPasteAction);
begin
  AText := DecodeEscapedUnicodeSequences(AText);
end;

procedure TfrmDisplaySongContent.loadFile(repofile: TRepoFile);
var
  songimport: TSong; // needed for checking the type
begin
  self.openFile := repofile;
  self.openFilePath := repoFile.FilePath;
  FLoading := True;
  try
    memoCode.Lines.Text := ReadTextFile(self.openFilePath);
  finally
    FLoading := False;
  end;
  lblSongNameContent.Caption := openFile.Name;
  self.hasChanged := False; // dont run markAsChanged as it may cause exceptions
  { if CCLI File than show conversion suggestion instead of editor }
  songimport := TSong.Create;
  songimport.importSongFile(openfile.FilePath);
  ccliimporthint.Visible := songimport.IsCCLIFile;
  FreeAndNil(songimport);
end;

procedure TfrmDisplaySongContent.markAsChanged(FileHasChanged: Boolean);
var
  papa: TTabSheet;
begin
  self.hasChanged := FileHasChanged;
  papa := Owner As TTabSheet;
  if FileHasChanged then
  begin
    if pos(' [*]', Papa.Caption) = 0 then Papa.Caption := Papa.Caption + ' [*]';
  end
  else
    Papa.Caption := openFile.Name;
end;

procedure TfrmDisplaySongContent.SaveFile;
begin
  memoCode.Lines.SaveToFile(self.openFilePath, TEncoding.UTF8);
  markAsChanged(False);
end;

function TfrmDisplaySongContent.RenameSongFile(newName: String): Boolean;
var
  newFilePath, fileExtension: String;
  changedoldstate: Boolean;
begin
  changedoldstate := hasChanged;
  // remember whether there are unsaved changes before the renaming
  FileExtension := ExtractSongFileExt(openFilePath);
  newName := Trim(newName);
  { Keep the file in its folder (songs may be located in sub folders) }
  newFilePath := ExtractFilePath(openFilePath) + newName + FileExtension;
  if (newName = '') Or (Pos('/', newName) > 0) Or (Pos('\', newName) > 0) Or
    (FileExists(NewFilePath)) Or
    (RenameFile(OpenFilePath, NewFilePath) = False) then
  begin
    ShowMessage(strFileCanNotBeRenamed);
    Exit(False);
  end;
  { Change all Variables of OpenFile Accordingly}
  openFile.Name := newName;
  openFile.FileName := newName + FileExtension;
  openFile.FileExtension := FileExtension;
  openFile.FilePath := newFilePath;
  self.openFilePath := newFilePath;
  frmSongEdit.loadRepoIntoSongListbox;
  { Do not reload the file from disk: this would discard unsaved changes }
  lblSongNameContent.Caption := newName;
  markAsChanged(changedoldstate);
  Result := True;
end;

end.
