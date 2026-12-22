unit lyricstests;

{$mode objfpc}{$H+}
{$codepage UTF8}

interface

uses
  Classes, SysUtils, fpcunit, testutils, testregistry, Lyrics,
  CantaraSonglib, FileUtil, LazUTF8, TestConstants;

type

  { TCCLIFileConversionTest }

  TCCLIFileConversionTest= class(TTestCase)
  protected
    procedure SetUp; override;
  published
    procedure TestCCLIToSongFormatConversionIsCorrect;
    procedure TestTagRecognitionFromSongFormatFiles;
    procedure TestCCLIFileWithoutTrailingEmptyLine;
    procedure TestFileNameWithDotInDirectory;
    procedure TestResetDoesNotDuplicateMetaData;
    procedure TestCCLIExportAsTextFile;
    procedure TestBrokenCCLIFileIsEmptyButStillCCLI;
    procedure TestMissingFileRaisesException;
    procedure TestTagWithHyphen;
    procedure TestUmlautsInEveryEncoding;
    procedure TestBilingualSongKeepsBothLanguages;
    procedure TestExportedSongCanBeImported;
    {$IFDEF LINUX}procedure TestLibraryCanCatchItsErrors;{$ENDIF}
    procedure TearDown; override;
  end;

implementation

{ Imports a file with the given bytes }
function ImportBytes(FileName: String; const Bytes: RawByteString): TSong;
var
  FilePath: String;
  Stream: TFileStream;
begin
  FilePath := GetTempDir(False) + FileName;
  Stream := TFileStream.Create(FilePath, fmCreate);
  try
    if Bytes <> '' then Stream.WriteBuffer(Bytes[1], Length(Bytes));
  finally
    Stream.Free;
  end;
  Result := TSong.Create;
  try
    try
      Result.importSongfile(FilePath);
    except
      Result.Free;
      raise;
    end;
  finally
    DeleteFile(FilePath);
  end;
end;

{ SongSelect hands out its files as .txt, too }
procedure TCCLIFileConversionTest.TestCCLIExportAsTextFile;
var
  TestSong: TSong;
begin
  TestSong := ImportBytes('cantara-test.txt',
    'Title'#10#10'Verse 1'#10'La la'#10#10'CCLI Song # 123'#10'Someone'#10);
  try
    AssertTrue('The file is not recognised as CCLI file', TestSong.IsCCLIFile);
    AssertEquals('Title', TestSong.MetaDict['title']);
    AssertEquals('123', TestSong.MetaDict['ccli_song_number']);
  finally
    TestSong.Free;
  end;
  TestSong := ImportBytes('cantara-test.txt', 'La la'#10#10'Le le'#10);
  try
    AssertFalse('The file is wrongly recognised as CCLI file', TestSong.IsCCLIFile);
    AssertEquals('cantara-test', TestSong.MetaDict['title']);
    AssertEquals(3, TestSong.output.Count);
  finally
    TestSong.Free;
  end;
end;

{ The editor opens such files as well, so there must not be an exception }
procedure TCCLIFileConversionTest.TestBrokenCCLIFileIsEmptyButStillCCLI;
var
  TestSong: TSong;
begin
  TestSong := ImportBytes('cantara-test.ccli', '');
  try
    AssertTrue('The song is not empty', TestSong.IsEmpty);
    AssertTrue('The file is not recognised as CCLI file', TestSong.IsCCLIFile);
    AssertTrue('There is no error message', TestSong.ImportError <> '');
  finally
    TestSong.Free;
  end;
end;

procedure TCCLIFileConversionTest.TestMissingFileRaisesException;
var
  TestSong: TSong;
begin
  TestSong := TSong.Create;
  try
    try
      TestSong.importSongfile('a file which does not exist.song');
    except
      on ESonglibError do Exit;
    end;
    Fail('There was no exception');
  finally
    TestSong.Free;
  end;
end;

{ The background of a song is chosen by such a tag }
procedure TCCLIFileConversionTest.TestTagWithHyphen;
var
  TestSong: TSong;
begin
  TestSong := ImportBytes('cantara-test.song',
    '#Background-Image: my sky.jpg'#10'#bible: John 3:16'#10#10'La la');
  try
    AssertEquals('my sky.jpg', TestSong.MetaDict['background-image']);
    AssertEquals('John 3:16', TestSong.MetaDict['bible']);
  finally
    TestSong.Free;
  end;
end;

procedure TCCLIFileConversionTest.TestUmlautsInEveryEncoding;
const
  { "Für dich", as UTF-8, UTF-8 with a byte order mark and Windows-1252 }
  Encoded: array[0..2] of RawByteString = (
    '#title: F'#$C3#$BC'r dich'#10#10'F'#$C3#$BC'r dich',
    #$EF#$BB#$BF'#title: F'#$C3#$BC'r dich'#10#10'F'#$C3#$BC'r dich',
    '#title: F'#$FC'r dich'#13#10#13#10'F'#$FC'r dich');
var
  TestSong: TSong;
  Content: RawByteString;
begin
  for Content In Encoded do
  begin
    TestSong := ImportBytes('cantara-täst.song', Content);
    try
      AssertEquals('Für dich', TestSong.MetaDict['title']);
      AssertEquals('Für dich', TestSong.output[0]);
      AssertEquals('cantara-täst', TestSong.FileNameWithoutEnding);
    finally
      TestSong.Free;
    end;
  end;
end;

procedure TCCLIFileConversionTest.TestBilingualSongKeepsBothLanguages;
var
  TestSong: TSong;
begin
  TestSong := ImportBytes('cantara-test.song', 'Hello'#10'---'#10'Hallo'#10#10'World');
  try
    AssertEquals('Hello,---,Hallo,,World', TestSong.output.CommaText);
  finally
    TestSong.Free;
  end;
end;

procedure TCCLIFileConversionTest.TestExportedSongCanBeImported;
var
  TestSong, Imported: TSong;
  FilePath: String;
begin
  FilePath := GetTempDir(False) + 'cantara-test-export.song';
  TestSong := TSong.Create;
  Imported := TSong.Create;
  try
    TestSong.importSongfile(TestDataDirectory + PathDelim +
      'Weiß ich den Weg auch nicht.ccli');
    TestSong.exportAsSongFile(FilePath);
    Imported.importSongfile(FilePath);
    AssertEquals(TestSong.output.Text, Imported.output.Text);
    AssertEquals(TestSong.MetaDict['title'], Imported.MetaDict['title']);
    AssertEquals(TestSong.MetaDict['author'], Imported.MetaDict['author']);
    AssertFalse('The exported file is still a CCLI file', Imported.IsCCLIFile);
  finally
    Imported.Free;
    TestSong.Free;
    DeleteFile(FilePath);
  end;
end;

{$IFDEF LINUX}
{ An error inside of the library would abort the whole program if the linker had not been
  told to add a table for the exception handling (--eh-frame-hdr) }
procedure TCCLIFileConversionTest.TestLibraryCanCatchItsErrors;
const
  { Positions within the header of a 64 bit ELF file }
  POS_TABLE_OFFSET = 32;
  POS_ENTRY_SIZE = 54;
  PT_GNU_EH_FRAME = $6474E550;
var
  Stream: TFileStream;
  TableOffset: QWord;
  EntrySize, EntryCount: Word;
  i: Integer;
begin
  Stream := TFileStream.Create(ParamStr(0), fmOpenRead or fmShareDenyNone);
  try
    Stream.Position := POS_TABLE_OFFSET;
    TableOffset := Stream.ReadQWord;
    Stream.Position := POS_ENTRY_SIZE;
    EntrySize := Stream.ReadWord;
    EntryCount := Stream.ReadWord;
    for i := 0 to EntryCount - 1 do
    begin
      Stream.Position := TableOffset + i * EntrySize;
      if Stream.ReadDWord = PT_GNU_EH_FRAME then Exit;
    end;
  finally
    Stream.Free;
  end;
  Fail('The program has been linked without --eh-frame-hdr');
end;
{$ENDIF}

procedure TCCLIFileConversionTest.TestCCLIToSongFormatConversionIsCorrect;
var
  CCLISongFiles, CCLISongConvert, SongFormatSong: TStringList;
  CCLIFileName: String;
  SongFormatFileName: String;
  TestSong: Lyrics.TSong;
begin
  CCLISongFiles := TStringList.Create;
  CCLISongConvert := TStringList.Create;
  SongFormatSong := TStringList.Create;
  try
    FindAllFiles(CCLISongFiles, TestDataDirectory, '*.ccli', True);
    for CCLIFileName in CCLISongFiles do
    begin
      try
        TestSong := TSong.Create;
        TestSong.importSongfile(CCLIFileName);
        CCLISongConvert.Text := TestSong.exportAsSongFile;
        SongFormatFileName := StringReplace(CCLIFileName, '.ccli', '.song', [rfReplaceAll]);
        if not FileExists(SongFormatFileName) then
          Fail(Format('The file "%s" does not exist.', [SongFormatFileName]));
        SongFormatSong.LoadFromFile(SongFormatFileName);
        if Trim(CCLISongConvert.Text) <> Trim(SongFormatSong.Text) then
           Fail('The converted output of ' + CCLIFileName + ' and ' + SongFormatFileName +
           ' is not equal.' + LineEnding + 'This is the output of the conversion: '
           + LineEnding + CCLISongConvert.Text);
      finally
        TestSong.Destroy;
      end;
    end;
  finally
    CCLISongConvert.Destroy;
    SongFormatSong.Destroy;
    CCLISongFiles.Destroy;
  end;
end;

procedure TCCLIFileConversionTest.TestTagRecognitionFromSongFormatFiles;
var TestSong: Lyrics.TSong;
begin
  TestSong := TSong.Create;
  try
    TestSong.importSongfile(TestDataDirectory + PathDelim +
                                              'Oh, What a Savior that He Died For Me.song');
    AssertTrue('Author Tag has not been recognised',
                       Testsong.MetaDict.KeyData['author'] = 'James McGranahan');
    AssertTrue('Title Tag has not been recognised correctly from filename',
                       Testsong.MetaDict.KeyData['title'] = 'Oh, What a Savior that He Died For Me');
  finally
    TestSong.Destroy;
  end;
end;

procedure TCCLIFileConversionTest.TestCCLIFileWithoutTrailingEmptyLine;
var
  TestSong: Lyrics.TSong;
  SongFile: TStringList;
  FilePath: String;
begin
  { The last song part ends at the end of the file (no empty line, no CCLI footer).
    This used to raise an index out of bounds exception. }
  FilePath := GetTempDir(False) + 'cantara-test-no-trailing-line.ccli';
  SongFile := TStringList.Create;
  TestSong := TSong.Create;
  try
    SongFile.Add('Test Song');
    SongFile.Add('');
    SongFile.Add('Verse 1');
    SongFile.Add('First line');
    SongFile.Add('Second line');
    SongFile.SaveToFile(FilePath);
    TestSong.importSongfile(FilePath);
    AssertTrue('The lyrics have not been imported',
      Pos('First line', TestSong.output.Text) > 0);
  finally
    TestSong.Free;
    SongFile.Free;
    DeleteFile(FilePath);
  end;
end;

procedure TCCLIFileConversionTest.TestFileNameWithDotInDirectory;
var
  TestSong: Lyrics.TSong;
  SongFile: TStringList;
  DirPath, FilePath: String;
begin
  DirPath := GetTempDir(False) + 'cantara-test.song';
  FilePath := DirPath + PathDelim + 'My Song.song';
  ForceDirectories(DirPath);
  SongFile := TStringList.Create;
  TestSong := TSong.Create;
  try
    SongFile.Add('Some lyrics');
    SongFile.SaveToFile(FilePath);
    TestSong.importSongfile(FilePath);
    AssertEquals('My Song', TestSong.FileNameWithoutEnding);
    AssertEquals('My Song', TestSong.MetaDict.KeyData['title']);
  finally
    TestSong.Free;
    SongFile.Free;
    DeleteFile(FilePath);
    RemoveDir(DirPath);
  end;
end;

procedure TCCLIFileConversionTest.TestResetDoesNotDuplicateMetaData;
var
  TestSong: Lyrics.TSong;
  MetaCount: Integer;
begin
  TestSong := TSong.Create;
  try
    TestSong.importSongfile(TestDataDirectory + PathDelim + 'ExampleCCLISong1.ccli');
    MetaCount := TestSong.MetaDict.Count;
    TestSong.Reset;
    AssertEquals('Reset duplicated the meta data', MetaCount, TestSong.MetaDict.Count);
  finally
    TestSong.Free;
  end;
end;

procedure TCCLIFileConversionTest.TearDown;
begin
  inherited TearDown;
end;

procedure TCCLIFileConversionTest.SetUp;
begin
end;


initialization

  RegisterTest(TCCLIFileConversionTest);
end.

