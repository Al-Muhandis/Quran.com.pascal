unit qurancomapi.json;

{
  qurancomapi - Quran.com API v4 client for Free Pascal / Lazarus.

  Low-level JSON and URL query helpers used by qurancomapi.types and
  qurancomapi.

  All strings are UTF-8. Helpers are null-safe: a missing key or a JSON null
  yields the requested default instead of raising, so mapping of optional
  API fields never fails.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpjson;

{ Cast AData to TJSONObject, nil when it is not an object (nil-safe). }
function QJObject(AData: TJSONData): TJSONObject;

{ Cast AData to TJSONArray, nil when it is not an array (nil-safe). }
function QJArray(AData: TJSONData): TJSONArray;

{ Navigate a dotted path ("verse.audio.url", "verses.0") through objects and
  arrays; nil when any component is missing or has the wrong type. }
function QJPath(AData: TJSONData; const APath: string): TJSONData;

{ String value of member AName, ADefault when absent, null or not a string. }
function QJStr(AData: TJSONData; const AName: string; const ADefault: string = ''): string;

{ Integer value of member AName, ADefault when absent or null. }
function QJInt(AData: TJSONData; const AName: string; const ADefault: Integer = 0): Integer;

{ Int64 value of member AName, ADefault when absent or null. }
function QJInt64(AData: TJSONData; const AName: string; const ADefault: Int64 = 0): Int64;

{ Boolean value of member AName, ADefault when absent or null. }
function QJBool(AData: TJSONData; const AName: string; const ADefault: Boolean = False): Boolean;

{ String value at a dotted path, ADefault when absent or not a string. }
function QJStrPath(AData: TJSONData; const APath: string; const ADefault: string = ''): string;

{ Percent-encode AValue for use in a URL query (RFC 3986, UTF-8). }
function QJEncodeQueryValue(const AValue: string): string;

{ Convert a fpjson string (UTF8String) to a plain string without character
  conversion. A plain assignment would translate the UTF-8 bytes to the
  ANSI codepage on Windows and destroy Arabic/Cyrillic text. }
function QJUTF8ToString(const AValue: UTF8String): string;

{ Build a query string from "name=value" pairs. Values are percent-encoded;
  pairs with an empty value are skipped. Returns '' when nothing is left. }
function QJBuildQuery(const APairs: array of string): string;

implementation

function QJUTF8ToString(const AValue: UTF8String): string;
var
  R: RawByteString;
begin
  R := AValue;
  SetCodePage(R, DefaultSystemCodePage, False);
  Result := R;
end;

function QJObject(AData: TJSONData): TJSONObject;
begin
  if (AData <> nil) and (AData.JSONType = jtObject) then
    Result := TJSONObject(AData)
  else
    Result := nil;
end;

function QJArray(AData: TJSONData): TJSONArray;
begin
  if (AData <> nil) and (AData.JSONType = jtArray) then
    Result := TJSONArray(AData)
  else
    Result := nil;
end;

function QJPath(AData: TJSONData; const APath: string): TJSONData;
var
  Parts: TStringList;
  I, Index: Integer;
begin
  Result := AData;
  if APath = '' then
    Exit;
  Parts := TStringList.Create;
  try
    Parts.Delimiter := '.';
    Parts.StrictDelimiter := True;
    Parts.DelimitedText := APath;
    for I := 0 to Parts.Count - 1 do
    begin
      if Result = nil then
        Break;
      if Result.JSONType = jtObject then
        Result := TJSONObject(Result).Find(Parts[I])
      else if Result.JSONType = jtArray then
      begin
        if TryStrToInt(Parts[I], Index) and (Index >= 0) and
           (Index < TJSONArray(Result).Count) then
          Result := TJSONArray(Result)[Index]
        else
          Result := nil;
      end
      else
        Result := nil;
    end;
  finally
    Parts.Free;
  end;
end;

function QJStr(AData: TJSONData; const AName: string; const ADefault: string): string;
var
  O: TJSONObject;
  D: TJSONData;
begin
  Result := ADefault;
  O := QJObject(AData);
  if O = nil then
    Exit;
  D := O.Find(AName);
  if (D <> nil) and (D.JSONType = jtString) then
    Result := QJUTF8ToString(D.AsString);
end;

function QJInt(AData: TJSONData; const AName: string; const ADefault: Integer): Integer;
var
  V: Int64;
begin
  V := QJInt64(AData, AName, ADefault);
  if (V > High(Integer)) or (V < Low(Integer)) then
    Result := ADefault
  else
    Result := Integer(V);
end;

function QJInt64(AData: TJSONData; const AName: string; const ADefault: Int64): Int64;
var
  O: TJSONObject;
  D: TJSONData;
begin
  Result := ADefault;
  O := QJObject(AData);
  if O = nil then
    Exit;
  D := O.Find(AName);
  if (D <> nil) and (D.JSONType = jtNumber) then
    Result := D.AsInt64;
end;

function QJBool(AData: TJSONData; const AName: string; const ADefault: Boolean): Boolean;
var
  O: TJSONObject;
  D: TJSONData;
begin
  Result := ADefault;
  O := QJObject(AData);
  if O = nil then
    Exit;
  D := O.Find(AName);
  if (D <> nil) and (D.JSONType = jtBoolean) then
    Result := D.AsBoolean;
end;

function QJStrPath(AData: TJSONData; const APath: string; const ADefault: string): string;
var
  D: TJSONData;
begin
  Result := ADefault;
  D := QJPath(AData, APath);
  if (D <> nil) and (D.JSONType = jtString) then
    Result := QJUTF8ToString(D.AsString);
end;

function QJEncodeQueryValue(const AValue: string): string;
const
  HexChars = '0123456789ABCDEF';
var
  I, P, N: Integer;
  B: Byte;
begin
  N := Length(AValue);
  Result := '';
  SetLength(Result, N * 3);
  P := 0;
  for I := 1 to N do
  begin
    B := Byte(AValue[I]);
    case B of
      Ord('A')..Ord('Z'), Ord('a')..Ord('z'), Ord('0')..Ord('9'),
      Ord('-'), Ord('_'), Ord('.'), Ord('~'):
        begin
          Inc(P);
          Result[P] := AnsiChar(B);
        end
    else
      begin
        Result[P + 1] := '%';
        Result[P + 2] := HexChars[(B shr 4) + 1];
        Result[P + 3] := HexChars[(B and $0F) + 1];
        Inc(P, 3);
      end;
    end;
  end;
  SetLength(Result, P);
end;

function QJBuildQuery(const APairs: array of string): string;
var
  I, P: Integer;
  Name, Value: string;
begin
  Result := '';
  for I := 0 to High(APairs) do
  begin
    P := Pos('=', APairs[I]);
    if P = 0 then
      Continue;
    Name := Copy(APairs[I], 1, P - 1);
    Value := Copy(APairs[I], P + 1, MaxInt);
    if Value = '' then
      Continue;
    if Result <> '' then
      Result := Result + '&';
    Result := Result + Name + '=' + QJEncodeQueryValue(Value);
  end;
end;

end.
