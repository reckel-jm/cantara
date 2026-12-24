{
  Loads and stores the template of the meta information in the settings file.

  Until version 2.7, Cantara used its own syntax for this, which was stored as
  "MetaDataSyntax". Now it is a Handlebars template, the same as in Cantara 3, and is
  stored as "MetaDataTemplate". A setting in the old syntax is converted once. It stays in the file
  untouched, because an older version of Cantara – or a Cantara 3 which takes over the
  settings, but does not know the new entry yet – could not read the new one.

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
unit MetaTemplate;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, IniFiles;

const
  SETTINGS_SECTION = 'Config';
  KEY_META_TEMPLATE = 'MetaDataTemplate';
  KEY_LEGACY_META_SYNTAX = 'MetaDataSyntax';

{ Loads the template. A setting in the old syntax is converted and stored in the new one.
  If there is no setting at all, the default template is returned. }
function LoadMetaTemplate(SettingsFile: TCustomIniFile; DefaultTemplate: String): String;
{ Stores the template }
procedure SaveMetaTemplate(SettingsFile: TCustomIniFile; Template: String);

implementation

uses
  CantaraSonglib;

const
  { An ini file has one line per setting }
  STORED_LINE_BREAK = '</br>';

function LoadMetaTemplate(SettingsFile: TCustomIniFile; DefaultTemplate: String): String;
begin
  if SettingsFile.ValueExists(SETTINGS_SECTION, KEY_META_TEMPLATE) then
    Result := StringReplace(SettingsFile.ReadString(SETTINGS_SECTION,
      KEY_META_TEMPLATE, ''), STORED_LINE_BREAK, LineEnding, [rfReplaceAll])
  else if SettingsFile.ValueExists(SETTINGS_SECTION, KEY_LEGACY_META_SYNTAX) then
  begin
    { The conversion takes care of the stored line breaks as well }
    Result := TrimRight(AdjustLineBreaks(SonglibConvertMetaSyntax(
      SettingsFile.ReadString(SETTINGS_SECTION, KEY_LEGACY_META_SYNTAX, ''))));
    SaveMetaTemplate(SettingsFile, Result);
    SettingsFile.UpdateFile;
  end
  else
    Result := DefaultTemplate;
end;

procedure SaveMetaTemplate(SettingsFile: TCustomIniFile; Template: String);
begin
  { The text of a memo ends with a line break, which would add up with every saving }
  SettingsFile.WriteString(SETTINGS_SECTION, KEY_META_TEMPLATE,
    StringReplace(TrimRight(Template), LineEnding, STORED_LINE_BREAK, [rfReplaceAll]));
end;

end.
