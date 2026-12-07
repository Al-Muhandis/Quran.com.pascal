program qurancomapi_tests;

{
  Console FPCUnit runner of the qurancomapi test suite.
  CI builds this project and runs: qurancomapi_tests --all --format=plain
}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes, SysUtils, consoletestrunner,
  testqurancomapi, testqurancomapi_models;

type

  { TQuranApiTestRunner }

  TQuranApiTestRunner = class(TTestRunner)
  end;

var
  Application: TQuranApiTestRunner;

begin
  Application := TQuranApiTestRunner.Create(nil);
  Application.Title := 'qurancomapi console tests';
  Application.Initialize;
  Application.Run;
  Application.Free;
end.
