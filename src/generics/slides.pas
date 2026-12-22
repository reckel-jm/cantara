{ Unit for handling the logic and structure of the slides in Cantara.
  The structure of the slide defines what a slide might represent, and which content is located in it.
  It does not handle the actual drawing.

  Copyright (C) 2023 Jan Martin Reckel

  This source is free software; you can redistribute it and/or modify it under
  the terms of the GNU General Public License as published by the Free
  Software Foundation; either version 3 of the License, or (at your option)
  any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY
  WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  A copy of the GNU General Public License is available on the World Wide Web
  at <http://www.gnu.org/copyleft/gpl.html>. You can also obtain it by writing
  to the Free Software Foundation, Inc., 51 Franklin Street - Fifth Floor,
  Boston, MA 02110-1335, USA.
}
unit slides;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Lyrics, fgl, PresentationModels;

type

  { A Slide does have to have a slide type. Depending on the type, the content which is available and the drawing/export
  should is handled differently. }
  SlideTypeEnum = (
                { SlideType which represents a slide which shows a song title at the beginning of a song. }
                TitleSlide,
                { SlideType which represents a slide which shows song content with a spoiler (next part) }
                SlideWithSpoiler,
                { SlideType which represents a slide which shows song content without a spoiler (next part) }
                SlideWithoutSpoiler,
                { SlideType which represents a slide which is empty and used as a placeholder }
                EmptySlide
                );

  {
    This record contains settings required for the correct generation of slides and its contents out of a song.
    It will be most likely loaded from the user settings.
  }
  TSlideSettings = record
    { Defines whether spoiler text is used. }
    SpoilerText: Boolean;
    { Defines whether there should be a title slide generated }
    TitleSlide: Boolean;
    { Show meta information in the buttom left corner of the first slide with song content }
    FirstSlideMeta: Boolean;
    { Show meta information in the buttom left corner of the last slide with song content }
    LastSlideMeta: Boolean;
    { Handlebars template used for generating meta information }
    MetaSyntax: String;
    { Add an empty slide between songs }
    EmptySlideBetweenSongs: Boolean;
    { The maximal number of lines which are allowed at one line }
    MaxSlideLineLength: Integer;
  end;

  { An Element of every slide which represents its text content. }
  TPartContent = class
  public
    MainText: String;
    SpoilerText: String;
    MetaText: String;
    constructor Create; overload;
  end;

  { Represents an abstraction of a slide to be shown. }
  TSlide = class
  public
    Song: TSong;
    PartContent: TPartContent;
    SlideType: SlideTypeEnum;
    ID: Integer;
    { When True, CustomStyle overrides the global presentation style for this slide. }
    HasCustomStyle: Boolean;
    CustomStyle: TPresentationStyleSettings;
    constructor Create; overload;
    destructor Destroy; override;

  end;

  TSlideList = specialize TFPGObjectList<TSlide>;

{ Create Presentation Data from a TSong with appropriate settings }
function CreatePresentationDataFromSong(Song: TSong; SlideSettings: TSlideSettings;
  var SlideCounter: Integer): TSlideList;
implementation

uses
  fpjson, jsonparser;

constructor TPartContent.Create;
begin
  inherited;
  MainText := '';
  SpoilerText := '';
  MetaText := '';
end;

constructor TSlide.Create;
begin
  inherited;
  self.PartContent := TPartContent.Create;
  self.HasCustomStyle := False;
end;

destructor TSlide.Destroy;
begin
  FreeAndNil(self.PartContent);
  if HasCustomStyle then
    DestroyPresentationStyleSettings(CustomStyle);
  inherited;
end;

{ The settings the way the cantara-songlib expects them }
function SlideSettingsToJSON(SlideSettings: TSlideSettings): String;
var
  Settings: TJSONObject;
begin
  Settings := TJSONObject.Create([
    'title_slide', SlideSettings.TitleSlide,
    'show_spoiler', SlideSettings.SpoilerText,
    'show_meta_information', TJSONObject.Create([
      { The title slide always shows the meta information }
      'title_slide', SlideSettings.TitleSlide,
      'first_slide', SlideSettings.FirstSlideMeta,
      'last_slide', SlideSettings.LastSlideMeta]),
    'meta_syntax', SlideSettings.MetaSyntax,
    'empty_last_slide', SlideSettings.EmptySlideBetweenSongs]);
  try
    { Without this value the slides are not wrapped }
    if SlideSettings.MaxSlideLineLength > 0 then
      Settings.Add('max_lines', SlideSettings.MaxSlideLineLength);
    Result := Settings.AsJSON;
  finally
    Settings.Free;
  end;
end;

{ Reads a text of a slide, which is null if there is none }
function ReadText(Content: TJSONObject; Name: String): String;
var
  Value: TJSONData;
begin
  Value := Content.Find(Name);
  if (Value = nil) Or (Value.IsNull) then Exit('');
  Result := AdjustLineBreaks(Value.AsString);
end;

{ Fills the slide with a slide of the cantara-songlib }
procedure ReadSlide(Slide: TSlide; Content: TJSONObject);
var
  Kind: String;
  Fields: TJSONObject;
begin
  { The content is an object with one single entry, named after the kind of the slide }
  Kind := Content.Names[0];
  Fields := Content.Items[0] as TJSONObject;
  case Kind of
    'Title':
    begin
      Slide.SlideType := TitleSlide;
      Slide.PartContent.MainText := ReadText(Fields, 'title_text');
      { The meta information of a title slide is shown below the title }
      Slide.PartContent.SpoilerText := ReadText(Fields, 'meta_text');
    end;
    'SingleLanguageMainContent':
    begin
      Slide.PartContent.MainText := ReadText(Fields, 'main_text');
      Slide.PartContent.SpoilerText := ReadText(Fields, 'spoiler_text');
      Slide.PartContent.MetaText := ReadText(Fields, 'meta_text');
      if Slide.PartContent.SpoilerText <> '' then
        Slide.SlideType := SlideWithSpoiler
      else
        Slide.SlideType := SlideWithoutSpoiler;
    end;
    else
      Slide.SlideType := EmptySlide;
  end;
end;

function CreatePresentationDataFromSong(Song: TSong; SlideSettings: TSlideSettings;
  var SlideCounter: Integer): TSlideList;
var
  SongSlides: TJSONArray;
  SongSlide: TJSONEnum;
  Slide: TSlide;
begin
  { The caller takes over the slides, so the list does not free them }
  Result := TSlideList.Create(False);
  SongSlides := GetJSON(Song.CreateSlidesJSON(SlideSettingsToJSON(SlideSettings))) as
    TJSONArray;
  try
    for SongSlide In SongSlides do
    begin
      Slide := TSlide.Create;
      Slide.Song := Song;
      Slide.ID := SlideCounter;
      Inc(SlideCounter);
      ReadSlide(Slide, (SongSlide.Value as TJSONObject).Objects['slide_content']);
      Result.Add(Slide);
    end;
  finally
    SongSlides.Free;
  end;
end;

end.
