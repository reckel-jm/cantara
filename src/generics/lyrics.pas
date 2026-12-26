{ <description>

  Copyright (C) 2023 Jan Martin Reckel <jm.reckel@t-online.de>

  This library is free software; you can redistribute it and/or modify it
  under the terms of the GNU Library General Public License as published by
  the Free Software Foundation; either version 3 of the License, or (at your
  option) any later version with the following modification:

  As a special exception, the copyright holders of this library give you
  permission to link this library with independent modules to produce an
  executable, regardless of the license terms of these independent modules,and
  to copy and distribute the resulting executable under terms of your choice,
  provided that you also meet, for each linked independent module, the terms
  and conditions of the license of that module. An independent module is a
  module which is not derived from or based on this library. If you modify
  this library, you may extend this exception to your version of the library,
  but you are not obligated to do so. If you do not wish to do so, delete this
  exception statement from your version.

  This program is distributed in the hope that it will be useful, but WITHOUT
  ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
  FITNESS FOR A PARTICULAR PURPOSE. See the GNU Library General Public License
  for more details.

  You should have received a copy of the GNU Library General Public License
  along with this library; if not, write to the Free Software Foundation,
  Inc., 51 Franklin Street - Fifth Floor, Boston, MA 02110-1335, USA.

}

{
This Unit provides the class TSong, which represents a song file.

The files are read by the cantara-songlib, the library Cantara 3 uses as well, so
that both programs understand a song in the same way. This unit only offers its
results in a form which is convenient in Pascal.

@author(Jan Martin Reckel)
}
unit lyrics;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fgl, CantaraSonglib;

const
  { The files the cantara-songlib can read, as a mask for searching them. Text files are
    either exports of CCLI SongSelect or in the song format. }
  SongFileMask = '*.song;*.cssf;*.yml;*.yaml;*.ccli;*.sng;*.txt';

type
  TStringDict = specialize TFPGMap<String, String>;

  TRepoFile = class(TObject)
  public
    Name: String;
    FileName: String;
    FilePath: String;
    FileExtension: String;
  end;

  TRepoArray = array of TRepoFile;

  { TSong }
  { The class TSong represents a song in Cantara. The supported formats are the
    ones of the cantara-songlib, see SongFileMask.

    Cantara 2 shows neither notes nor more than two languages. If a file contains
    several languages, the main one and the first of the others are kept, as if they had
    been written in the song format: the second one is shown in place of the spoiler. }
  TSong = class
  private
    FSong: TSonglibSong;
    FFormat: String;
    FImportError: String;
    { Takes over a song of the library and reads its content }
    procedure TakeSong(Song: TSonglibSong);
    procedure ReadSongInfo;
    { Keeps two languages of a song which has more than one }
    procedure ReduceToTwoLanguages;
    { Raises an exception if nothing has been imported yet }
    procedure RequireSong;
  public
    { The file path where the song is located physically on the filesystem }
    CompleteFilePath: String;
    { The file name without ending }
    FileNameWithoutEnding: String;
    { contains the lyrics in their right order: an empty line separates two parts, a
      line with --- the two languages of a part. Changing it does not change the song. }
    output: TStringList;
    { contains all the MetaData of the songs. The keys are in lower case. Changing it
      does not change the song. }
    MetaDict: TStringDict;
    constructor Create; overload;
    destructor Destroy; override;
    { Function to import a song file into the song. An exception is raised if the file
      can not be read. If it can be read, but does not contain a valid song, the song is
      empty and ImportError tells the reason. }
    procedure importSongfile(filepath: String);
    { Imports a song in the song format. The title is used if there is none in the text. }
    procedure importSongFromStringList(stringlist: TStringList; Title: String);
    { Fills a Handlebars template with the meta data of the song. The result is empty if
      the template is not valid. }
    function ParseMetaData(Template: String): String;
    { Checks whether a template can be used for ParseMetaData }
    function IsValidMetaTemplate(Template: String; out ErrorMessage: String): Boolean;
    { The slides of the song as JSON, see the unit Slides }
    function CreateSlidesJSON(SettingsJSON: String): String;
    procedure exportAsSongFile(outputfilename: String);
    function ExportAsSongFile: String;
    function IsCCLIFile: Boolean;
    { Resets the song to its original state }
    procedure Reset;
    function IsEmpty: Boolean;
    { Why the content of the file is not a valid song, otherwise empty }
    property ImportError: String read FImportError;
  end;

  TSongList = specialize TFPGObjectList<TSong>;

{ The ending of a song file, which consists of two parts for .song.yml files }
function ExtractSongFileExt(const FileName: String): String;
{ The name of a song file without its directory and its ending }
function ExtractSongName(const FileName: String): String;
{ Whether the ending is one of the supported formats }
function IsSongFile(const FileName: String): Boolean;

implementation

uses
  fpjson, jsonparser;

const
  FORMAT_CCLI = 'ccli';
  FORMAT_SONG = 'song';
  { Stands for the lyrics whose language is not stated in the file }
  UNNAMED_LANGUAGE = 'default';
  LANGUAGE_SEPARATOR = '---';

function ExtractSongFileExt(const FileName: String): String;
var
  InnerExt: String;
begin
  Result := ExtractFileExt(FileName);
  if SameText(Result, '.yml') Or SameText(Result, '.yaml') then
  begin
    InnerExt := ExtractFileExt(ChangeFileExt(ExtractFileName(FileName), ''));
    if SameText(InnerExt, '.song') then Result := InnerExt + Result;
  end;
end;

function ExtractSongName(const FileName: String): String;
begin
  Result := ExtractFileName(FileName);
  SetLength(Result, Length(Result) - Length(ExtractSongFileExt(Result)));
end;

function IsSongFile(const FileName: String): Boolean;
var
  Extension: String;
begin
  Extension := LowerCase(ExtractFileExt(FileName));
  Result := (Extension <> '') And
    (Pos(';*' + Extension + ';', ';' + SongFileMask + ';') > 0);
end;

{ Finds the main language of a song and the first one of the others. The result is false
  if there is only one language. }
function FindTwoLanguages(const SongJSON: String; out Main, Second: String): Boolean;
var
  Song: TJSONObject;
  Part, Content: TJSONEnum;
  ContentType, Language: TJSONData;
  Languages: TStringList;
  Candidate: String;
begin
  Main := '';
  Second := '';
  Languages := TStringList.Create;
  Song := GetJSON(SongJSON) as TJSONObject;
  try
    { Lyrics without a language are in the default one of the song }
    Main := UNNAMED_LANGUAGE;
    if not Song.Nulls['default_language'] then
      Main := LowerCase(Trim(Song.Strings['default_language']));
    for Part In Song.Arrays['parts'] do
      for Content In (Part.Value as TJSONObject).Arrays['contents'] do
      begin
        ContentType := (Content.Value as TJSONObject).Find('content_type');
        { Notes and chords do not have a language }
        if not (ContentType is TJSONObject) then Continue;
        Language := ContentType.FindPath('Lyrics.language');
        if Language = nil then Continue;
        if Language is TJSONObject then
          Languages.Add(TJSONObject(Language).Strings['Specific'])
        else
          Languages.Add(Main);
      end;
    if Languages.Count = 0 then Exit(False);
    if Languages.IndexOf(Main) < 0 then Main := Languages[0];
    for Candidate In Languages do
      if Candidate <> Main then
      begin
        Second := Candidate;
        Exit(True);
      end;
    Result := False;
  finally
    Song.Free;
    Languages.Free;
  end;
end;

{ Writes a song with two languages in the song format }
function WriteBilingualSong(Song: TSonglibSong; const Main, Second: String): String;
var
  Settings: TJSONObject;
  SongSlides: TJSONArray;
  SongSlide, Row: TJSONEnum;
  Rows: TJSONArray;
  Lines: TStringList;
  Line: String;
begin
  Lines := TStringList.Create;
  SongSlides := nil;
  Settings := TJSONObject.Create([
    'title_slide', False,
    'show_spoiler', False,
    'empty_last_slide', False,
    'language', TJSONObject.Create(['Complex', TJSONArray.Create([
      TJSONObject.Create(['Lyrics', Main]), TJSONObject.Create(['Lyrics', Second])])])]);
  try
    { The tags are the lines in front of the lyrics }
    Lines.Text := SonglibToSongFormat(Song);
    while (Lines.Count > 0) And (Pos('#', Lines[Lines.Count - 1]) <> 1) do
      Lines.Delete(Lines.Count - 1);
    { Without a maximum of lines, every slide is a part of the song in singing order. It
      has a row for each language in which the part is available. }
    SongSlides := GetJSON(SonglibSlides(Song, Settings.AsJSON)) as TJSONArray;
    for SongSlide In SongSlides do
    begin
      Rows := SongSlide.Value.FindPath('slide_content.Complex.rows') as TJSONArray;
      Line := '';
      for Row In Rows do
      begin
        Lines.Add(Line);
        Lines.Add((Row.Value as TJSONObject).Strings['content']);
        Line := LANGUAGE_SEPARATOR;
      end;
    end;
    Result := Lines.Text;
  finally
    SongSlides.Free;
    Settings.Free;
    Lines.Free;
  end;
end;

constructor TSong.Create;
begin
  inherited;
  self.output := TStringList.Create;
  self.MetaDict := TStringDict.Create;
end;

destructor TSong.Destroy;
begin
  SonglibFree(FSong);
  self.output.Free;
  self.MetaDict.Free;
  inherited;
end;

procedure TSong.importSongfile(filepath: String);
begin
  TakeSong(SonglibOpenFile(filepath));
  self.CompleteFilePath := filepath;
  self.FileNameWithoutEnding := ExtractSongName(filepath);
end;

procedure TSong.importSongFromStringList(stringlist: TStringList; Title: String);
begin
  TakeSong(SonglibOpenText(stringlist.Text, Title + '.song'));
  self.CompleteFilePath := '';
  self.FileNameWithoutEnding := Title;
end;

procedure TSong.TakeSong(Song: TSonglibSong);
begin
  SonglibFree(FSong);
  FSong := Song;
  ReadSongInfo;
  ReduceToTwoLanguages;
end;

procedure TSong.ReduceToTwoLanguages;
var
  Main, Second, FileFormat: String;
  Reduced: TSonglibSong;
begin
  { The song format has two languages at most, and the library handles them already }
  if (FFormat = FORMAT_SONG) Or (FImportError <> '') then Exit;
  if not FindTwoLanguages(SonglibToJSON(FSong), Main, Second) then Exit;
  Reduced := SonglibOpenText(WriteBilingualSong(FSong, Main, Second), 'reduced.song');
  SonglibFree(FSong);
  FSong := Reduced;
  FileFormat := FFormat;
  ReadSongInfo;
  FFormat := FileFormat;
end;

procedure TSong.ReadSongInfo;
var
  Info, Tags: TJSONObject;
  Line: TJSONEnum;
  i: Integer;
begin
  self.output.Clear;
  self.MetaDict.Clear;
  Info := GetJSON(SonglibInfo(FSong)) as TJSONObject;
  try
    FFormat := Info.Strings['format'];
    { The error is null if there is none }
    if Info.Nulls['error'] then FImportError := ''
    else
      FImportError := Info.Strings['error'];
    Tags := Info.Objects['tags'];
    for i := 0 to Tags.Count - 1 do
      self.MetaDict.Add(Tags.Names[i], AdjustLineBreaks(Tags.Items[i].AsString));
    for Line In Info.Arrays['lyrics'] do
      self.output.Add(Line.Value.AsString);
  finally
    Info.Free;
  end;
end;

procedure TSong.RequireSong;
begin
  if FSong = nil then
    raise ESonglibError.Create('No song has been imported.');
end;

function TSong.ParseMetaData(Template: String): String;
begin
  RequireSong;
  try
    Result := AdjustLineBreaks(SonglibRenderMeta(FSong, Template));
  except
    on ESonglibError do Result := '';
  end;
end;

function TSong.IsValidMetaTemplate(Template: String; out ErrorMessage: String): Boolean;
begin
  RequireSong;
  ErrorMessage := '';
  try
    SonglibRenderMeta(FSong, Template);
  except
    on E: ESonglibError do ErrorMessage := E.Message;
  end;
  Result := ErrorMessage = '';
end;

function TSong.CreateSlidesJSON(SettingsJSON: String): String;
begin
  RequireSong;
  Result := SonglibSlides(FSong, SettingsJSON);
end;

procedure TSong.exportAsSongFile(outputfilename: String);
var
  outputcontent: TStringList;
begin
  outputcontent := TStringList.Create;
  try
    outputcontent.Text := self.ExportAsSongFile;
    outputcontent.SaveToFile(outputfilename, TEncoding.UTF8);
  finally
    outputcontent.Free;
  end;
end;

function TSong.ExportAsSongFile: String;
begin
  RequireSong;
  Result := Trim(AdjustLineBreaks(SonglibToSongFormat(FSong)));
end;

function TSong.IsCCLIFile: Boolean;
begin
  Result := FFormat = FORMAT_CCLI;
end;

procedure TSong.Reset;
begin
  if self.CompleteFilePath <> '' then
    self.importSongfile(self.CompleteFilePath)
  else if FSong <> nil then
    ReadSongInfo;
end;

function TSong.IsEmpty: Boolean;
begin
  Result := (output.Count = 0);
end;

end.
