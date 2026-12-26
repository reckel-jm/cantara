{
  The unit textfilehandler contains the enum datatype TFileHandlingStatus and
  the class TTextFileHandler which is a safe wrapper around reading and
  writing text files.
}
unit textfilehandler;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Strings;

type
  TFileHandlingStatus = (StatusInactive, StatusSuccess,
    StatusErrorFileDoesNotExist, StatusErrorPermission);
  {
    This Class handles the save loading and saving of text files.
  }

  { TTextFileHandler }

  TTextFileHandler = class(TObject)
  private
    fFileHandlingStatus: TFileHandlingStatus;
    fErrorMessage: string;
    function FileExtensionIsInFileName(FileName: string; FileExtension: string): boolean;
  public
    property FileHandlingStatus: TFileHandlingStatus read fFileHandlingStatus;
    property ErrorMessage: string read fErrorMessage;
    { Saves a textfile to file and ensures it has a certain file ending if set
    File Extension is with the dot (.)}
    procedure SaveTextFile(textfile: string; var filepath: string;
      fileending: string);
    function OpenTextFile(filepath: string): string;
    { Resets the file handler }
    procedure Reset;
    constructor Create; overload;
    destructor Destroy; override;
  end;

{ Turns the content of a text file into UTF-8 by the same rules as the cantara-songlib:
  the byte order mark decides. Without one, the text is UTF-8 if it is valid and encoded
  in Windows-1252 otherwise, like the files of older SongBeamer versions. }
function DecodeText(const Bytes: RawByteString): String;
{ Reads a text file in any of these encodings }
function ReadTextFile(const FilePath: String): String;

implementation

uses
  LazUTF8, LConvEncoding;

function DecodeText(const Bytes: RawByteString): String;
var
  Decoded: RawByteString;
  Wide: UnicodeString;
  i: Integer;
begin
  if Copy(Bytes, 1, 3) = #$EF#$BB#$BF then
    Decoded := Copy(Bytes, 4, Length(Bytes))
  else if (Copy(Bytes, 1, 2) = #$FF#$FE) Or (Copy(Bytes, 1, 2) = #$FE#$FF) then
  begin
    SetLength(Wide, Length(Bytes) div 2 - 1);
    for i := 1 to Length(Wide) do
      if Bytes[1] = #$FF then
        Wide[i] := WideChar(Ord(Bytes[2 * i + 1]) or (Ord(Bytes[2 * i + 2]) shl 8))
      else
        Wide[i] := WideChar(Ord(Bytes[2 * i + 2]) or (Ord(Bytes[2 * i + 1]) shl 8));
    Decoded := UTF8Encode(Wide);
  end
  else if FindInvalidUTF8Codepoint(PChar(Bytes), Length(Bytes)) < 0 then
    Decoded := Bytes
  else
    Decoded := CP1252ToUTF8(Bytes);
  SetCodePage(Decoded, CP_UTF8, False);
  Result := Decoded;
end;

function ReadTextFile(const FilePath: String): String;
var
  Stream: TFileStream;
  Bytes: RawByteString = '';
begin
  Stream := TFileStream.Create(FilePath, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Bytes, Stream.Size);
    if Bytes <> '' then Stream.ReadBuffer(Bytes[1], Length(Bytes));
  finally
    Stream.Free;
  end;
  Result := DecodeText(Bytes);
end;

{ TTextFileHandler }

function TTextFileHandler.FileExtensionIsInFileName(FileName: string;
  FileExtension: string): boolean;
begin
  Result := ExtractFileExt(FileName) = FileExtension;
end;

procedure TTextFileHandler.SaveTextFile(textfile: string; var filepath: string;
  fileending: string);
var
  HandlerStringList: TStringList;
begin
  HandlerStringList := TStringList.Create;
  HandlerStringList.Text := textfile;
  if (not (FileEnding = '')) and
    (not FileExtensionIsInFileName(filepath, fileending)) then
  begin
    filepath := filepath + fileending;
  end;
  try
    HandlerStringList.SaveToFile(filepath, TEncoding.UTF8);
    Self.fFileHandlingStatus := StatusSuccess;
  except
    on E: EInOutError do
    begin
      Self.fFileHandlingStatus := StatusErrorPermission;
      Self.fErrorMessage := E.Message;
    end;
  end;
  HandlerStringList.Destroy;
end;

function TTextFileHandler.OpenTextFile(filepath: string): string;
var
  HandlerStringList: TStringList;
begin
  if not FileExists(filepath) then
  begin
    Self.fFileHandlingStatus := StatusErrorFileDoesNotExist;
    Exit('');
  end
  else
  begin
    HandlerStringList := TStringList.Create;
    try
      HandlerStringList.LoadFromFile(filepath, TEncoding.UTF8);
      Result := HandlerStringList.Text;
      Self.fFileHandlingStatus := StatusSuccess;
    except
      on E: EInOutError do
      begin
        Self.fFileHandlingStatus := StatusErrorPermission;
        Self.fErrorMessage := E.Message;
      end;
    end;
    HandlerStringList.Destroy;
  end;
end;

procedure TTextFileHandler.Reset;
begin
  Self.fFileHandlingStatus := StatusInactive;
  Self.fErrorMessage := '';
end;

constructor TTextFileHandler.Create;
begin
  Self.Reset;
end;

destructor TTextFileHandler.Destroy;
begin
  inherited Destroy;
end;

end.
