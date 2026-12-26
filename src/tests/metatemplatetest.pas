unit metatemplatetest;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, IniFiles, fpcunit, testregistry, MetaTemplate, Lyrics;

type

  { TMetaTemplateTest }

  TMetaTemplateTest = class(TTestCase)
  private
    FilePath: String;
    SettingsFile: TIniFile;
    { Closes the settings file and opens it again }
    procedure Reopen;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDefaultTemplate;
    procedure TestOldSettingIsConverted;
    procedure TestConversionHappensOnlyOnce;
    procedure TestEmptySettingStaysEmpty;
    procedure TestTemplateSurvivesSaving;
    procedure TestConvertedDefaultTemplateShowsTheSame;
  end;

implementation

const
  DEFAULT_TEMPLATE = '{{title}}';
  OLD_SYNTAX = '{%author%}Autor: {author}</br>{%bible%}Bibelstelle: {bible}</br>' +
    '{%ccli-songnumber%}CCLI Liednummer: {ccli-songnumber} | Lizensnummer: ' +
    '{ccli-licensenumber}</br>';

procedure TMetaTemplateTest.SetUp;
begin
  FilePath := GetTempDir(False) + 'cantara-test-settings.cfg';
  DeleteFile(FilePath);
  SettingsFile := TIniFile.Create(FilePath);
end;

procedure TMetaTemplateTest.TearDown;
begin
  FreeAndNil(SettingsFile);
  DeleteFile(FilePath);
end;

procedure TMetaTemplateTest.Reopen;
begin
  FreeAndNil(SettingsFile);
  SettingsFile := TIniFile.Create(FilePath);
end;

procedure TMetaTemplateTest.TestDefaultTemplate;
begin
  AssertEquals(DEFAULT_TEMPLATE, LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE));
  AssertFalse('The default template has been stored',
    SettingsFile.ValueExists(SETTINGS_SECTION, KEY_META_TEMPLATE));
end;

procedure TMetaTemplateTest.TestOldSettingIsConverted;
const
  Expected = '{{#if author}}Autor: {{author}}{{/if}}' + LineEnding +
    '{{#if bible}}Bibelstelle: {{bible}}{{/if}}' + LineEnding +
    '{{#if [ccli-songnumber]}}CCLI Liednummer: {{[ccli-songnumber]}} | ' +
    'Lizensnummer: {{[ccli-licensenumber]}}{{/if}}';
begin
  SettingsFile.WriteString(SETTINGS_SECTION, KEY_LEGACY_META_SYNTAX, OLD_SYNTAX);
  AssertEquals(Expected, LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE));
  { It has been stored, and the old setting is still there for older versions }
  Reopen;
  AssertTrue('The converted template has not been stored',
    SettingsFile.ValueExists(SETTINGS_SECTION, KEY_META_TEMPLATE));
  AssertEquals(Expected, LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE));
  AssertEquals(OLD_SYNTAX,
    SettingsFile.ReadString(SETTINGS_SECTION, KEY_LEGACY_META_SYNTAX, ''));
end;

procedure TMetaTemplateTest.TestConversionHappensOnlyOnce;
begin
  SettingsFile.WriteString(SETTINGS_SECTION, KEY_LEGACY_META_SYNTAX, OLD_SYNTAX);
  LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE);
  SaveMetaTemplate(SettingsFile, '{{author}}');
  AssertEquals('{{author}}', LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE));
end;

{ Someone who has deleted the template does not want to get the default one back }
procedure TMetaTemplateTest.TestEmptySettingStaysEmpty;
begin
  SettingsFile.WriteString(SETTINGS_SECTION, KEY_LEGACY_META_SYNTAX, '');
  AssertEquals('', LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE));
  Reopen;
  AssertEquals('', LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE));
end;

procedure TMetaTemplateTest.TestTemplateSurvivesSaving;
const
  Template = '{{title}} = "ä"' + LineEnding + LineEnding + '{{#if a}}詞{{/if}}';
begin
  SaveMetaTemplate(SettingsFile, Template + LineEnding);
  SettingsFile.UpdateFile;
  Reopen;
  AssertEquals(Template, LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE));
end;

procedure TMetaTemplateTest.TestConvertedDefaultTemplateShowsTheSame;
var
  Song: TSong;
  Content: TStringList;
  Template: String;
begin
  SettingsFile.WriteString(SETTINGS_SECTION, KEY_LEGACY_META_SYNTAX, OLD_SYNTAX);
  Template := LoadMetaTemplate(SettingsFile, DEFAULT_TEMPLATE);
  Song := TSong.Create;
  Content := TStringList.Create;
  try
    { The tags as they have been written by former versions of Cantara … }
    Content.AddStrings(['#author: John Newton', '#ccli-songnumber: 1',
      '#ccli-licensenumber: 2', '', 'La la']);
    Song.importSongFromStringList(Content, 'My Song');
    AssertEquals('Autor: John Newton' + LineEnding +
      'CCLI Liednummer: 1 | Lizensnummer: 2', Song.ParseMetaData(Template));
    { … and as they are written now }
    Content.Clear;
    Content.AddStrings(['#ccli_song_number: 1', '#ccli_license_number: 2', '', 'La la']);
    Song.importSongFromStringList(Content, 'My Song');
    AssertEquals('CCLI Liednummer: 1 | Lizensnummer: 2', Song.ParseMetaData(Template));
  finally
    Content.Free;
    Song.Free;
  end;
end;

initialization

  RegisterTest(TMetaTemplateTest);
end.
