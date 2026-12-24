unit songformatstest;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Lyrics, Slides, TextFileHandler,
  ContentSelectionModel;

type

  { Tests that every format of the cantara-songlib can be used }

  { TSongFormatsTest }

  TSongFormatsTest = class(TTestCase)
  private
    Song: TSong;
    { Imports a song which is given as text }
    procedure ImportText(const FileName, Content: String);
    { All slides as "main text|spoiler", separated by an empty line }
    function SlidesAsText(MaxLines: Integer = 0): String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFileNames;
    procedure TestRepositoryContainsEveryFormat;
    procedure TestEveryFormatHasSlides;
    procedure TestStructuredFileOnlyHasMetaData;
    procedure TestNotesAreNotShown;
    procedure TestSecondLanguageOfSongBeamerFile;
    procedure TestThirdLanguageIsLeftOut;
    procedure TestDefaultLanguageComesFirst;
    procedure TestPartsWithoutLanguageAreKept;
    procedure TestLongBilingualPartIsSplit;
    procedure TestBilingualSongCanBeExported;
    procedure TestBrokenFileIsEmpty;
    procedure TestTextEncodings;
  end;

implementation

const
  { The test files of the library }
  LibraryData = 'cantara-songlib' + PathDelim + 'tests' + PathDelim + 'data' + PathDelim;

procedure TSongFormatsTest.SetUp;
begin
  Song := TSong.Create;
end;

procedure TSongFormatsTest.TearDown;
begin
  FreeAndNil(Song);
end;

procedure TSongFormatsTest.ImportText(const FileName, Content: String);
var
  FilePath: String;
  Stream: TFileStream;
begin
  FilePath := GetTempDir(False) + FileName;
  Stream := TFileStream.Create(FilePath, fmCreate);
  try
    if Content <> '' then Stream.WriteBuffer(Content[1], Length(Content));
  finally
    Stream.Free;
  end;
  try
    Song.importSongfile(FilePath);
  finally
    DeleteFile(FilePath);
  end;
end;

function TSongFormatsTest.SlidesAsText(MaxLines: Integer): String;
var
  Settings: TSlideSettings;
  SlideList: TSlideList;
  Slide: TSlide;
  SlideCounter: Integer = 0;
begin
  Settings := Default(TSlideSettings);
  Settings.MaxSlideLineLength := MaxLines;
  SlideList := CreatePresentationDataFromSong(Song, Settings, SlideCounter);
  try
    SlideList.FreeObjects := True;
    Result := '';
    for Slide In SlideList do
    begin
      if Result <> '' then Result := Result + #10#10;
      Result := Result + Slide.PartContent.MainText;
      if Slide.PartContent.SpoilerText <> '' then
        Result := Result + '|' + Slide.PartContent.SpoilerText;
    end;
    Result := StringReplace(Result, LineEnding, #10, [rfReplaceAll]);
  finally
    SlideList.Free;
  end;
end;

procedure TSongFormatsTest.TestFileNames;
begin
  AssertEquals('A.b', ExtractSongName('songs.yml' + PathDelim + 'A.b.song.yml'));
  AssertEquals('.song.yml', ExtractSongFileExt('A.b.song.yml'));
  AssertEquals('.Song.YAML', ExtractSongFileExt('A.Song.YAML'));
  AssertEquals('A', ExtractSongName('A.yml'));
  AssertEquals('.sng', ExtractSongFileExt('A.song.sng'));
  AssertEquals('A.song', ExtractSongName('A.song.sng'));
  AssertTrue(IsSongFile('A.SNG'));
  AssertTrue(IsSongFile('A.cssf'));
  AssertFalse(IsSongFile('A.songtex'));
  AssertFalse(IsSongFile('A.ng'));
  AssertFalse(IsSongFile('A'));
end;

procedure TSongFormatsTest.TestRepositoryContainsEveryFormat;
var
  Repository: TRepositoryModel;
  SongFile: TContentFile;
  Extensions: TStringList;
begin
  Repository := TRepositoryModel.Create;
  Extensions := TStringList.Create;
  try
    Extensions.Sorted := True;
    Extensions.Duplicates := dupIgnore;
    Repository.LoadRepository(ExcludeTrailingPathDelimiter(LibraryData));
    for SongFile In Repository.RepositoryFiles do
    begin
      Extensions.Add(ExtractSongFileExt(SongFile.FilePath));
      AssertEquals(0, Pos('.song', SongFile.DisplayName));
    end;
    AssertEquals('.ccli,.cssf,.sng,.song,.song.yml,.txt', Extensions.CommaText);
  finally
    Extensions.Free;
    Repository.Free;
  end;
end;

procedure TSongFormatsTest.TestEveryFormatHasSlides;
const
  Files: array of String = ('Amazing Grace.song', 'Amazing Grace.song.yml',
    'Amazing Grace.sng', 'Weiß ich den Weg auch nicht.ccli',
    'Grosser Gott wir loben dich.sng');
var
  FileName: String;
begin
  for FileName In Files do
  begin
    Song.importSongfile(LibraryData + FileName);
    AssertEquals(FileName, '', Song.ImportError);
    AssertFalse(FileName + ' is empty', Song.IsEmpty);
    AssertTrue(FileName + ' has no slides', SlidesAsText <> '');
  end;
  AssertEquals('Grosser Gott wir loben dich', Song.FileNameWithoutEnding);
  AssertEquals('Großer Gott, wir loben dich;', Song.output[0]);
end;

{ The library does not read the lyrics of this format yet. This test fails as soon as it
  does: then the hint in the changelog is outdated. }
procedure TSongFormatsTest.TestStructuredFileOnlyHasMetaData;
begin
  { Not the file of the library: Git may check it out with the line breaks of Windows,
    with which the library does not find the end of the meta data. }
  ImportText('cantara-test.cssf', '#title: T'#10'#author: John Newton'#10#10 +
    '#stanza.1'#10'A -- ma -- zing grace'#10);
  AssertEquals('John Newton', Song.MetaDict['author']);
  AssertTrue(Song.IsEmpty);
end;

procedure TSongFormatsTest.TestNotesAreNotShown;
begin
  Song.importSongfile(LibraryData + 'Tochter Zion.song.yml');
  AssertEquals('Tochter Zion, freue dich!', Song.output[0]);
  AssertEquals(0, Pos('fis', SlidesAsText));
end;

procedure TSongFormatsTest.TestSecondLanguageOfSongBeamerFile;
begin
  Song.importSongfile(LibraryData + 'Bilingual Test.sng');
  AssertEquals('Zeile eins'#10'Zeile zwei|line one'#10'line two'#10#10 +
    'Kehrvers|Chorus line', SlidesAsText);
  AssertEquals('Bilingual Test', Song.MetaDict['title']);
  AssertEquals('Test Author', Song.MetaDict['author']);
end;

procedure TSongFormatsTest.TestThirdLanguageIsLeftOut;
begin
  ImportText('cantara-test.sng', '#LangCount=3'#10'#Title=T'#10'---'#10 +
    'eins'#10'one'#10'un'#10'---'#10'zwei'#10'two'#10'deux'#10);
  AssertEquals('eins|one'#10#10'zwei|two', SlidesAsText);
end;

const
  BilingualYaml = 'version: 0.1'#10'title: T'#10'default_language: de'#10'parts:'#10 +
    '- type: stanza'#10'  contents:'#10 +
    '  - {type: lyrics, number: 1, language: en, content: "one"}'#10 +
    '  - {type: lyrics, number: 1, language: de, content: "eins"}'#10;

procedure TSongFormatsTest.TestDefaultLanguageComesFirst;
begin
  ImportText('cantara-test.song.yml', BilingualYaml);
  AssertEquals('', Song.ImportError);
  AssertEquals('eins|one', SlidesAsText);
  AssertEquals('cantara-test', Song.FileNameWithoutEnding);
end;

procedure TSongFormatsTest.TestPartsWithoutLanguageAreKept;
begin
  ImportText('cantara-test.yml', BilingualYaml +
    '  - {type: lyrics, number: 2, content: "zwei"}'#10 +
    '  - {type: lyrics, number: 3, language: en, content: "three"}'#10);
  AssertEquals('', Song.ImportError);
  AssertEquals('eins|one'#10#10'zwei'#10#10'three', SlidesAsText);
end;

procedure TSongFormatsTest.TestLongBilingualPartIsSplit;
begin
  ImportText('cantara-test.sng', '#LangCount=2'#10'#Title=T'#10'---'#10 +
    'a1'#10'b1'#10'a2'#10'b2'#10'a3'#10'b3'#10'a4'#10'b4'#10);
  AssertEquals('a1'#10'a2|b1'#10'b2'#10#10'a3'#10'a4|b3'#10'b4', SlidesAsText(2));
end;

procedure TSongFormatsTest.TestBilingualSongCanBeExported;
var
  Before: String;
  Content: TStringList;
begin
  Song.importSongfile(LibraryData + 'Bilingual Test.sng');
  Before := SlidesAsText;
  Content := TStringList.Create;
  try
    Content.Text := Song.ExportAsSongFile;
    Song.importSongFromStringList(Content, 'Other');
  finally
    Content.Free;
  end;
  AssertEquals(Before, SlidesAsText);
  AssertEquals('Bilingual Test', Song.MetaDict['title']);
end;

procedure TSongFormatsTest.TestBrokenFileIsEmpty;
begin
  ImportText('cantara-test.yml', 'title: [');
  AssertTrue(Song.IsEmpty);
  AssertTrue(Song.ImportError <> '');
end;

procedure TSongFormatsTest.TestTextEncodings;
begin
  AssertEquals('für 🎵', DecodeText('für 🎵'));
  AssertEquals('für', DecodeText(#$EF#$BB#$BF'f'#$C3#$BC'r'));
  AssertEquals('für', DecodeText('f'#$FC'r'));
  AssertEquals('ü🎵', DecodeText(#$FF#$FE#$FC#$00#$3C#$D8#$B5#$DF));
  AssertEquals('ü🎵', DecodeText(#$FE#$FF#$00#$FC#$D8#$3C#$DF#$B5));
  AssertEquals('', DecodeText(''));
  AssertEquals('', DecodeText(#$FF#$FE));
  { This file is encoded in UTF-16 }
  AssertEquals(1, Pos('#LangCount=2', ReadTextFile(LibraryData + 'Bilingual Test.sng')));
end;

initialization

  RegisterTest(TSongFormatsTest);
end.
