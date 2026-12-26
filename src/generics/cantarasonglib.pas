{
  Bindings to the cantara-songlib, the library written in Rust which reads the
  song files for both Cantara 2 and Cantara 3.

  The library itself is documented in src/cantara-songlib/docs/c-interface.md.
  This unit is the only one which talks to it directly: it turns the C strings
  into Pascal ones, frees them and raises an exception if something fails.
  Everything else should use the class TSong of the unit Lyrics.

  Copyright (C) 2026 Jan Martin Reckel

  This source is free software; you can redistribute it and/or modify it under
  the terms of the GNU General Public License as published by the Free
  Software Foundation; either version 3 of the License, or (at your option)
  any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY
  WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.
}
unit CantaraSonglib;

{$mode ObjFPC}{$H+}

interface

uses
  SysUtils;

type
  { Raised if the library reports a failure }
  ESonglibError = class(Exception);

  { A song which is held by the library. Has to be freed with SonglibFree. }
  TSonglibSong = type Pointer;

{ The version of the library }
function SonglibVersion: String;

{ Reads a song file }
function SonglibOpenFile(const FilePath: String): TSonglibSong;
{ Reads a song from a text. The file name (which does not need to exist) decides
  about the format and the title if there is none in the text. }
function SonglibOpenText(const Content, FileName: String): TSonglibSong;
{ Frees a song and sets it to nil. Nil is ignored. }
procedure SonglibFree(var Song: TSonglibSong);

{ Format, title, tags and lyrics of a song as JSON }
function SonglibInfo(Song: TSonglibSong): String;
{ The slides of a song as JSON }
function SonglibSlides(Song: TSonglibSong; const SettingsJSON: String): String;
{ Fills a Handlebars template with the meta data of a song }
function SonglibRenderMeta(Song: TSonglibSong; const Template: String): String;
{ The song as the content of a .song file }
function SonglibToSongFormat(Song: TSonglibSong): String;
{ Everything the library knows about a song (parts, languages, notes...) as JSON. Fails
  if the content of the file is not a valid song. }
function SonglibToJSON(Song: TSonglibSong): String;
{ Converts the meta data syntax which was used until Cantara 2.7 to Handlebars }
function SonglibConvertMetaSyntax(const Source: String): String;

implementation

{$MACRO ON}
{$IFDEF WINDOWS}
  {$DEFINE SONGLIB_EXTERNAL := cdecl; external 'cantara_songlib.dll'}
{$ELSE}
  {$DEFINE SONGLIB_EXTERNAL := cdecl; external}
  {$LINKLIB cantara_songlib, static}
  {$IFDEF LINUX}
    {$LINKLIB gcc_s}
    {$LINKLIB pthread}
    {$LINKLIB dl}
    {$LINKLIB m}
  {$ENDIF}
  {$LINKLIB c}
{$ENDIF}

function cantara_songlib_version: PChar; SONGLIB_EXTERNAL;
procedure cantara_string_free(Text: PChar); SONGLIB_EXTERNAL;
function cantara_song_open_file(Path: PChar; Error: PPChar): Pointer; SONGLIB_EXTERNAL;
function cantara_song_open_text(Content, FileName: PChar; Error: PPChar): Pointer;
  SONGLIB_EXTERNAL;
procedure cantara_song_free(Song: Pointer); SONGLIB_EXTERNAL;
function cantara_song_info(Song: Pointer): PChar; SONGLIB_EXTERNAL;
function cantara_song_slides(Song: Pointer; Settings: PChar; Error: PPChar): PChar;
  SONGLIB_EXTERNAL;
function cantara_song_render_meta(Song: Pointer; Template: PChar; Error: PPChar): PChar;
  SONGLIB_EXTERNAL;
function cantara_song_to_classic(Song: Pointer): PChar; SONGLIB_EXTERNAL;
function cantara_song_to_json(Song: Pointer; Error: PPChar): PChar; SONGLIB_EXTERNAL;
function cantara_convert_meta_syntax(Source: PChar): PChar; SONGLIB_EXTERNAL;

{ The library speaks UTF-8 on every platform }
function FromLibrary(Text: PChar): String;
var
  Copied: RawByteString;
begin
  Copied := Text;
  SetCodePage(Copied, CP_UTF8, False);
  Result := Copied;
end;

{ Copies a string of the library and frees the original }
function TakeString(Text: PChar): String;
begin
  try
    Result := FromLibrary(Text);
  finally
    cantara_string_free(Text);
  end;
end;

procedure RaiseError(Error: PChar);
begin
  if Error = nil then
    raise ESonglibError.Create('The cantara-songlib reported an error.')
  else
    raise ESonglibError.Create(TakeString(Error));
end;

function SonglibVersion: String;
begin
  Result := FromLibrary(cantara_songlib_version);
end;

function SonglibOpenFile(const FilePath: String): TSonglibSong;
var
  Error: PChar = nil;
begin
  Result := cantara_song_open_file(PChar(UTF8String(FilePath)), @Error);
  if Result = nil then RaiseError(Error);
end;

function SonglibOpenText(const Content, FileName: String): TSonglibSong;
var
  Error: PChar = nil;
begin
  Result := cantara_song_open_text(PChar(UTF8String(Content)),
    PChar(UTF8String(FileName)), @Error);
  if Result = nil then RaiseError(Error);
end;

procedure SonglibFree(var Song: TSonglibSong);
begin
  cantara_song_free(Song);
  Song := nil;
end;

function SonglibInfo(Song: TSonglibSong): String;
var
  Info: PChar;
begin
  Info := cantara_song_info(Song);
  if Info = nil then RaiseError(nil);
  Result := TakeString(Info);
end;

function SonglibSlides(Song: TSonglibSong; const SettingsJSON: String): String;
var
  SlidesJSON: PChar;
  Error: PChar = nil;
begin
  SlidesJSON := cantara_song_slides(Song, PChar(UTF8String(SettingsJSON)), @Error);
  if SlidesJSON = nil then RaiseError(Error);
  Result := TakeString(SlidesJSON);
end;

function SonglibRenderMeta(Song: TSonglibSong; const Template: String): String;
var
  Rendered: PChar;
  Error: PChar = nil;
begin
  Rendered := cantara_song_render_meta(Song, PChar(UTF8String(Template)), @Error);
  if Rendered = nil then RaiseError(Error);
  Result := TakeString(Rendered);
end;

function SonglibToSongFormat(Song: TSonglibSong): String;
var
  Content: PChar;
begin
  Content := cantara_song_to_classic(Song);
  if Content = nil then RaiseError(nil);
  Result := TakeString(Content);
end;

function SonglibToJSON(Song: TSonglibSong): String;
var
  Error: PChar = nil;
  JSON: PChar;
begin
  JSON := cantara_song_to_json(Song, @Error);
  if JSON = nil then RaiseError(Error);
  Result := TakeString(JSON);
end;

function SonglibConvertMetaSyntax(const Source: String): String;
var
  Converted: PChar;
begin
  Converted := cantara_convert_meta_syntax(PChar(UTF8String(Source)));
  if Converted = nil then RaiseError(nil);
  Result := TakeString(Converted);
end;

end.
