program qurancomapi_gui;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  { Full widestring manager: without it the FPC stub turns every char above
    Latin-1 into "?" during the UTF8Decode round-trip inside fcl-json. }
  cwstring,
  {$ENDIF}
  Interfaces, Forms, GuiTestRunner, testqurancomapi, testqurancomapi_models,
  qurancomapi.client;

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TGuiTestRunner, TestRunner);
  Application.Run;
end.

