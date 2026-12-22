unit slidestest;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, Lyrics, Slides;

type

  { TSlidesTest }

  TSlidesTest = class(TTestCase)
  private
    Song: TSong;
    SlideList: TSlideList;
    SlideCounter: Integer;
    { Creates the slides of a song with the given lines }
    procedure CreateSlides(Lines: array of String; Settings: TSlideSettings);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSimpleSong;
    procedure TestSpoiler;
    procedure TestSecondLanguageIsShownWithoutSpoiler;
    procedure TestLinesAreDistributedEvenly;
    procedure TestTitleSlideAndEmptySlide;
    procedure TestMetaData;
    procedure TestInvalidMetaTemplateHidesMetaData;
  end;

implementation

function PlainSettings: TSlideSettings;
begin
  Result.SpoilerText := False;
  Result.TitleSlide := False;
  Result.FirstSlideMeta := False;
  Result.LastSlideMeta := False;
  Result.MetaSyntax := '';
  Result.EmptySlideBetweenSongs := False;
  Result.MaxSlideLineLength := 0;
end;

procedure TSlidesTest.CreateSlides(Lines: array of String; Settings: TSlideSettings);
var
  Content: TStringList;
begin
  Content := TStringList.Create;
  try
    Content.AddStrings(Lines);
    Song.importSongFromStringList(Content, 'My Song');
  finally
    Content.Free;
  end;
  SlideList := CreatePresentationDataFromSong(Song, Settings, SlideCounter);
end;

procedure TSlidesTest.SetUp;
begin
  Song := TSong.Create;
  SlideList := nil;
  SlideCounter := 0;
end;

procedure TSlidesTest.TearDown;
begin
  { The list which is handed over does not own its slides }
  if Assigned(SlideList) then SlideList.FreeObjects := True;
  FreeAndNil(SlideList);
  FreeAndNil(Song);
end;

procedure TSlidesTest.TestSimpleSong;
begin
  SlideCounter := 5;
  CreateSlides(['One', 'Two', '', 'Three'], PlainSettings);
  AssertEquals(2, SlideList.Count);
  AssertEquals('One' + LineEnding + 'Two', SlideList[0].PartContent.MainText);
  AssertEquals('', SlideList[0].PartContent.SpoilerText);
  AssertTrue(SlideList[0].SlideType = SlideWithoutSpoiler);
  AssertTrue(SlideList[0].Song = Song);
  AssertEquals('Three', SlideList[1].PartContent.MainText);
  AssertEquals(6, SlideList[1].ID);
  AssertEquals(7, SlideCounter);
end;

procedure TSlidesTest.TestSpoiler;
var
  Settings: TSlideSettings;
begin
  Settings := PlainSettings;
  Settings.SpoilerText := True;
  CreateSlides(['One', '', 'Two'], Settings);
  AssertEquals('Two', SlideList[0].PartContent.SpoilerText);
  AssertTrue(SlideList[0].SlideType = SlideWithSpoiler);
  AssertTrue(SlideList[1].SlideType = SlideWithoutSpoiler);
end;

procedure TSlidesTest.TestSecondLanguageIsShownWithoutSpoiler;
begin
  CreateSlides(['Hello', '---', 'Hallo', '', 'World', '---', 'Welt'], PlainSettings);
  AssertEquals(2, SlideList.Count);
  AssertEquals('Hello', SlideList[0].PartContent.MainText);
  AssertEquals('Hallo', SlideList[0].PartContent.SpoilerText);
  AssertTrue(SlideList[0].SlideType = SlideWithSpoiler);
end;

procedure TSlidesTest.TestLinesAreDistributedEvenly;
var
  Settings: TSlideSettings;
begin
  Settings := PlainSettings;
  Settings.MaxSlideLineLength := 4;
  CreateSlides(['1', '2', '3', '4', '5'], Settings);
  AssertEquals(2, SlideList.Count);
  AssertEquals('4' + LineEnding + '5', SlideList[1].PartContent.MainText);
end;

procedure TSlidesTest.TestTitleSlideAndEmptySlide;
var
  Settings: TSlideSettings;
begin
  Settings := PlainSettings;
  Settings.TitleSlide := True;
  Settings.EmptySlideBetweenSongs := True;
  Settings.MetaSyntax := '{{author}}';
  CreateSlides(['#author: Jörg "Joe" Müller', '', 'La la'], Settings);
  AssertEquals(3, SlideList.Count);
  AssertTrue(SlideList[0].SlideType = TitleSlide);
  AssertEquals('My Song', SlideList[0].PartContent.MainText);
  AssertEquals('Jörg "Joe" Müller', SlideList[0].PartContent.SpoilerText);
  AssertEquals('', SlideList[1].PartContent.MetaText);
  AssertTrue(SlideList[2].SlideType = EmptySlide);
  AssertEquals('', SlideList[2].PartContent.MainText);
end;

procedure TSlidesTest.TestMetaData;
var
  Settings: TSlideSettings;
begin
  Settings := PlainSettings;
  Settings.FirstSlideMeta := True;
  { The line of the missing tag must not leave a gap }
  Settings.MetaSyntax := '{{title}}' + LineEnding +
    '{{#if author}}Author: {{author}}{{/if}}' + LineEnding + 'Bible: {{bible}}';
  CreateSlides(['#bible: John 3:16', '', 'One', '', 'Two'], Settings);
  AssertEquals('My Song' + LineEnding + 'Bible: John 3:16',
    SlideList[0].PartContent.MetaText);
  AssertEquals('', SlideList[1].PartContent.MetaText);
end;

procedure TSlidesTest.TestInvalidMetaTemplateHidesMetaData;
var
  Settings: TSlideSettings;
  ErrorMessage: String;
begin
  Settings := PlainSettings;
  Settings.FirstSlideMeta := True;
  Settings.MetaSyntax := '{{#if title}}{{title}}';
  CreateSlides(['One'], Settings);
  AssertEquals('', SlideList[0].PartContent.MetaText);
  AssertEquals('', Song.ParseMetaData(Settings.MetaSyntax));
  AssertFalse(Song.IsValidMetaTemplate(Settings.MetaSyntax, ErrorMessage));
  AssertTrue('There is no error message', ErrorMessage <> '');
  AssertTrue(Song.IsValidMetaTemplate('{{title}}', ErrorMessage));
end;

initialization

  RegisterTest(TSlidesTest);
end.
