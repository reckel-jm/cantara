unit wordwraptest;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testutils, testregistry, presentationcanvas;

type

  TWordWrapTest= class(TTestCase)
  published
    procedure TestHookUp;
  end;

implementation

procedure TWordWrapTest.TestHookUp;
var
  TestString, ResultString: String;
begin
  TestString := 'Amazing grace, how sweet the sound,' + LineEnding +
  'That saved a wretch like me!' + LineEnding +
  'I once was lost, but now am found,' + LineEnding +
  'Was blind, but now I see.';

  ResultString := PresentationCanvas.GetWordWrappedString(TestString, 'Arial', 18, [fsBold], 100);
  AssertTrue(ResultString, ResultString = TestString);
end;



initialization

  RegisterTest(TWordWrapTest);
end.

