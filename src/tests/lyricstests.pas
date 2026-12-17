unit lyricstests;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testutils, testregistry, Slides, Lyrics,
  FileUtil, TestConstants;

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
    procedure TearDown; override;
  end;

implementation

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

