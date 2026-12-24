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
    ones of the cantara-songlib, first of all:
   * CCLI-Songselect
   * Song Format }
  TSong = class
  private
    FSong: TSonglibSong;
    FFormat: String;
    FImportError: String;
    { Takes over a song of the library and reads its content }
    procedure TakeSong(Song: TSonglibSong);
    procedure ReadSongInfo;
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

implementation

uses
  fpjson, jsonparser;

const
  FORMAT_CCLI = 'ccli';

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
  { ChangeFileExt only strips the extension of the file name itself, so dots in
    directory names (e.g. "/home/user/songs.song/Song.song") do not matter. }
  self.FileNameWithoutEnding := ChangeFileExt(ExtractFileName(filepath), '');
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
