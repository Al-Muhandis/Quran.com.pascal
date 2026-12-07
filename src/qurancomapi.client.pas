unit qurancomapi.client;

{
  qurancomapi - Quran.com API v4 client for Free Pascal / Lazarus.

  TQuranClient gives typed access to https://api.quran.com/api/v4:
  chapters and their info, verses in every script variant with words,
  translations, tafsirs, audio, search, juzs, mushafs and full-Quran
  text dumps - suitable for sites, servers and bots.

  Short example:

    Client := TQuranClient.Create;
    try
      Client.DefaultLanguage := 'ru';
      WriteLn(Client.VerseText('2:255'));                    // Uthmani
      WriteLn(Client.VerseTranslationText('2:255', 20));     // Kuliev
      WriteLn(Client.TafsirText('2:255', 169));              // Ibn Kathir
      WriteLn(Client.AyahAudioURL('2:255', 7));              // Alafasy mp3
    finally
      Client.Free;
    end;

  All strings are UTF-8.

  HTTPS needs OpenSSL on the host. Windows ships no OpenSSL runtime: put
  libssl-1_1-x64.dll + libcrypto-1_1-x64.dll (or ssleay32.dll + libeay32.dll)
  next to the executable or on PATH. On Linux install the openssl runtime.

  TQuranClient instances are not thread-safe; create one per thread.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, StrUtils, fphttpclient, opensslsockets, ssockets, fpjson,
  jsonscanner, jsonparser, qurancomapi.types, qurancomapi.json;

type
  { Transport failure (StatusCode = 0) or API error response (HTTP 4xx/5xx). }
  EQuranAPIError = class(Exception)
  public
    { HTTP status code, 0 for transport-level failures }
    StatusCode: Integer;
    { Raw response body when any }
    ResponseBody: string;
    constructor Create(AStatus: Integer; const AMessage, ABody: string);
  end;

  { Parameters of the /verses endpoints. Empty / zero members are omitted
    from the request. Use QuranVersesRequestDefault for a ready-made set:
    Req := QuranVersesRequestDefault; Req.TranslationIDs := '20'; }
  TQuranVersesRequest = record
    { Language for translated names ('ru', 'en', ...), '' = client default }
    Language: string;
    { Comma-separated verse fields ('text_uthmani,text_imlaei').
      When empty the field of Script is requested. }
    VerseFields: string;
    { Script convenience used when VerseFields = '' (default qsUthmani) }
    Script: TQuranScript;
    { Comma-separated translation resource ids ('20', '20,131') }
    TranslationIDs: string;
    { Extra translation fields, e.g. 'resource_name' }
    TranslationFields: string;
    { Request per-word data }
    Words: Boolean;
    { Comma-separated word fields ('text_uthmani,translation') }
    WordFields: string;
    { Translation ids for word translations }
    WordTranslationIDs: string;
    { Recitation id to embed per-verse audio url and timing, 0 = none }
    AudioRecitationID: Integer;
    { 1-based page; 0 (default) = fetch all pages via automatic pagination }
    Page: Integer;
    { Page size; 0 = API default (10), automatic pagination uses 50 }
    PerPage: Integer;
  end;

  { Typed client of the Quran.com API v4. }
  TQuranClient = class
  private
    FBaseURL: string;
    FAudioBaseURL: string;
    FDefaultLanguage: string;
    FUserAgent: string;
    FConnectTimeout: Integer;
    FIOTimeout: Integer;
    FHttpClient: TFPHttpClient;
    FLastPagination: TQuranPagination;
  private
    function GetHttpClient: TFPHttpClient;
    function BuildURL(const APath, AQuery: string): string;
    function LanguageParam(const ALanguage: string): string;
    function DoGet(const APath, AQuery: string): string;
    function DoGetJSON(const APath, AQuery: string): TJSONData;
    function ResourceMember(AData: TJSONData; const AKey: string): TJSONData;
    function VersesQuery(const AReq: TQuranVersesRequest; APage, APerPage: Integer): string;
    function VersesInternal(const AResourcePath: string;
      const AReq: TQuranVersesRequest): TQuranVerseList;
    function VerseInternal(const AResourcePath, AQuery: string): TQuranVerse;
    function AudioFilesInternal(const AResourcePath: string): TQuranAudioFileList;
    procedure SetConnectTimeout(AValue: Integer);
    procedure SetIOTimeout(AValue: Integer);
  public
    constructor Create;
    destructor Destroy; override;

    { --- Escape hatches -------------------------------------------------- }

    { Raw response body of an arbitrary API path; raises EQuranAPIError on
      HTTP failures. AQuery is a ready query string ('language=ru'). }
    function RawText(const APath: string; const AQuery: string = ''): string;
    { Parsed JSON object of an arbitrary API path; caller owns the result. }
    function RawJSON(const APath: string; const AQuery: string = ''): TJSONObject;

    { --- Quran structure ------------------------------------------------- }

    function Chapters(const ALanguage: string = ''): TQuranChapterList;
    function Chapter(AID: Integer; const ALanguage: string = ''): TQuranChapter;
    function ChapterInfo(AID: Integer; const ALanguage: string = ''): TQuranChapterInfo;
    function Juzs: TQuranJuzList;
    function Mushafs: TQuranMushafList;
    function Languages: TQuranLanguageList;
    function Translations(const ALanguage: string = ''): TQuranResourceInfoList;
    function Tafsirs(const ALanguage: string = ''): TQuranResourceInfoList;
    function Reciters(const ALanguage: string = ''): TQuranReciterList;
    function VerseMedia: TQuranResourceInfoList;
    { Recitation style names -> descriptions; caller owns the result. }
    function RecitationStyles: TStrings;

    { --- Verses ----------------------------------------------------------- }

    { Verses of a chapter; automatic pagination covers every verse when
      AReq.Page = 0 (default). }
    function Verses(AChapter: Integer; const AReq: TQuranVersesRequest): TQuranVerseList;
    function VersesByPage(APage: Integer; const AReq: TQuranVersesRequest): TQuranVerseList;
    function VersesByJuz(AJuz: Integer; const AReq: TQuranVersesRequest): TQuranVerseList;
    function VersesByHizb(AHizb: Integer; const AReq: TQuranVersesRequest): TQuranVerseList;
    function VersesByRubElHizb(ARubElHizb: Integer; const AReq: TQuranVersesRequest): TQuranVerseList;
    function VersesByManzil(AManzil: Integer; const AReq: TQuranVersesRequest): TQuranVerseList;
    function VersesByRuku(ARuku: Integer; const AReq: TQuranVersesRequest): TQuranVerseList;
    { A single verse by key like '2:255'; raises EQuranError on bad keys. }
    function Verse(const AVerseKey: string; const AReq: TQuranVersesRequest): TQuranVerse;
    function RandomVerse(const AReq: TQuranVersesRequest): TQuranVerse;
    { Whole Quran in one call (6236 verses, verses carry verse_key + text). }
    function FullQuran(AScript: TQuranScript = qsUthmani): TQuranVerseList;
    { Whole translation of the Quran in one call, VerseKey derived from
      position. May be unavailable for some resources (API quirk). }
    function FullTranslation(ATranslationID: Integer): TQuranFullTranslationList;

    { --- One-call conveniences -------------------------------------------- }

    { Arabic text of a verse in the requested script. }
    function VerseText(const AVerseKey: string;
      AScript: TQuranScript = qsUthmani): string;
    { Text of a translation resource, '' when the id was not returned. }
    function VerseTranslationText(const AVerseKey: string;
      ATranslationID: Integer): string;
    { Tafsir of one ayah. }
    function Tafsir(const AVerseKey: string; ATafsirID: Integer): TQuranTafsirContent;
    function TafsirText(const AVerseKey: string; ATafsirID: Integer): string;

    { --- Audio ------------------------------------------------------------ }

    { Absolute URL of one verse audio. }
    function AyahAudioURL(const AVerseKey: string; ARecitationID: Integer): string;
    function ChapterAudio(AChapter, ARecitationID: Integer): TQuranAudioFileList;
    function JuzAudio(AJuz, ARecitationID: Integer): TQuranAudioFileList;
    function PageAudio(APage, ARecitationID: Integer): TQuranAudioFileList;
    function RubElHizbAudio(ARubElHizb, ARecitationID: Integer): TQuranAudioFileList;
    function ManzilAudio(AManzil, ARecitationID: Integer): TQuranAudioFileList;
    function RukuAudio(ARuku, ARecitationID: Integer): TQuranAudioFileList;

    { --- Search ------------------------------------------------------------- }

    { Full-text search; APage is 0-based, APageSize limits results per page. }
    function Search(const AQuery: string; const ALanguage: string = '';
      APage: Integer = 0; APageSize: Integer = 10): TQuranSearchResult;

    { --- Configuration ------------------------------------------------------ }

    property BaseURL: string read FBaseURL write FBaseURL;
    { Base for resolving relative audio URLs, see AudioAbsoluteURL }
    property AudioBaseURL: string read FAudioBaseURL write FAudioBaseURL;
    { Language used when a call passes '' }
    property DefaultLanguage: string read FDefaultLanguage write FDefaultLanguage;
    property UserAgent: string read FUserAgent write FUserAgent;
    property ConnectTimeout: Integer read FConnectTimeout write SetConnectTimeout;
    property IOTimeout: Integer read FIOTimeout write SetIOTimeout;
    { Advanced tuning (proxy, certificates, events). Owned by the client. }
    property HttpClient: TFPHttpClient read GetHttpClient;
    { Pagination of the last list call. }
    property LastPagination: TQuranPagination read FLastPagination;
  end;

  { A ready-made TQuranVersesRequest: Uthmani text, automatic pagination. }
  function QuranVersesRequestDefault: TQuranVersesRequest;

implementation

{ Extract the API error message from a response body, e.g. the JSON
  body returned on HTTP 404 with member "error" holding 'Ayah not found'. }
function APIErrorFromBody(const ABody: string): string;
var
  Parser: TJSONParser;
  Data: TJSONData;
begin
  Result := '';
  if (ABody = '') or (Pos('{', ABody) = 0) then
    Exit;
  Parser := TJSONParser.Create(ABody, [joUTF8]);
  try
    try
      Data := Parser.Parse;
    except
      Exit;
    end;
    try
      Result := QJStr(Data, 'error');
    finally
      Data.Free;
    end;
  finally
    Parser.Free;
  end;
end;

{ EQuranAPIError }

constructor EQuranAPIError.Create(AStatus: Integer; const AMessage, ABody: string);
begin
  inherited Create(AMessage);
  StatusCode := AStatus;
  ResponseBody := ABody;
end;

{ TQuranVersesRequest }

function QuranVersesRequestDefault: TQuranVersesRequest;
begin
  Result := Default(TQuranVersesRequest); // zeroed strings/ints; qsUthmani = 0
  Result.Script := qsUthmani;
end;

{ TQuranClient }

constructor TQuranClient.Create;
begin
  inherited Create;
  FBaseURL := QURAN_API_URL;
  FAudioBaseURL := QURAN_AUDIO_URL;
  FDefaultLanguage := 'en';
  FUserAgent := 'qurancomapi/' + QURANCOMAPI_VERSION + ' (Free Pascal/Lazarus)';
  FConnectTimeout := 15000;
  FIOTimeout := 30000;
  FLastPagination := TQuranPagination.Create;
end;

destructor TQuranClient.Destroy;
begin
  FreeAndNil(FLastPagination);
  FreeAndNil(FHttpClient);
  inherited Destroy;
end;

procedure TQuranClient.SetConnectTimeout(AValue: Integer);
begin
  FConnectTimeout := AValue;
  if FHttpClient <> nil then
    FHttpClient.ConnectTimeout := AValue;
end;

procedure TQuranClient.SetIOTimeout(AValue: Integer);
begin
  FIOTimeout := AValue;
  if FHttpClient <> nil then
    FHttpClient.IOTimeout := AValue;
end;

function TQuranClient.GetHttpClient: TFPHttpClient;
begin
  if FHttpClient = nil then
  begin
    FHttpClient := TFPHttpClient.Create(nil);
    FHttpClient.AllowRedirect := True;
    FHttpClient.AddHeader('Accept', 'application/json');
    if FUserAgent <> '' then
      FHttpClient.AddHeader('User-Agent', FUserAgent);
    FHttpClient.ConnectTimeout := FConnectTimeout;
    FHttpClient.IOTimeout := FIOTimeout;
  end;
  Result := FHttpClient;
end;

function TQuranClient.BuildURL(const APath, AQuery: string): string;
begin
  Result := FBaseURL;
  if (Result <> '') and (Result[Length(Result)] = '/') then
    SetLength(Result, Length(Result) - 1);
  Result := Result + '/' + APath;
  if AQuery <> '' then
    Result := Result + '?' + AQuery;
end;

function TQuranClient.LanguageParam(const ALanguage: string): string;
begin
  if ALanguage <> '' then
    Result := ALanguage
  else
    Result := FDefaultLanguage;
end;

function TQuranClient.DoGet(const APath, AQuery: string): string;
var
  HC: TFPHttpClient;
  MS: TStringStream;
  Status: Integer;
  APIError: string;
begin
  HC := GetHttpClient;
  MS := TStringStream.Create('');
  try
    try
      HC.Get(BuildURL(APath, AQuery), MS);
    except
      on E: EHTTPClient do
        raise EQuranAPIError.Create(0, 'Quran.com request failed: ' + E.Message, '');
      on E: ESocketError do
        raise EQuranAPIError.Create(0, 'Quran.com connection failed: ' + E.Message, '');
    end;
    Status := HC.ResponseStatusCode;
    if (Status < 200) or (Status > 299) then
    begin
      APIError := APIErrorFromBody(MS.DataString);
      if APIError = '' then
        APIError := Copy(MS.DataString, 1, 120);
      raise EQuranAPIError.Create(Status,
        Format('Quran.com API error (HTTP %d): %s', [Status, APIError]),
        MS.DataString);
    end;
    Result := MS.DataString;
  finally
    MS.Free;
  end;
end;

function TQuranClient.DoGetJSON(const APath, AQuery: string): TJSONData;
var
  Body: string;
  Parser: TJSONParser;
begin
  Body := DoGet(APath, AQuery);
  Parser := TJSONParser.Create(Body, [joUTF8]);
  try
    try
      Result := Parser.Parse;
    except
      on E: EParserError do
        raise EQuranError.Create('Quran.com API returned invalid JSON: ' + E.Message);
    end;
  finally
    Parser.Free;
  end;
end;

function TQuranClient.ResourceMember(AData: TJSONData; const AKey: string): TJSONData;
begin
  Result := QJPath(AData, AKey);
  if Result = nil then
    raise EQuranError.CreateFmt('Quran.com API: no "%s" in response', [AKey]);
end;

function TQuranClient.VersesQuery(const AReq: TQuranVersesRequest;
  APage, APerPage: Integer): string;
var
  Fields: string;
begin
  Fields := AReq.VerseFields;
  if Fields = '' then
    Fields := QuranScriptField(AReq.Script);
  Result := QJBuildQuery([
    'language=' + LanguageParam(AReq.Language),
    'fields=' + Fields,
    'translations=' + AReq.TranslationIDs,
    'translations_fields=' + AReq.TranslationFields,
    'words=' + IfThen(AReq.Words, 'true', ''),
    'word_fields=' + AReq.WordFields,
    'word_translations=' + AReq.WordTranslationIDs,
    'audio=' + IfThen(AReq.AudioRecitationID > 0, IntToStr(AReq.AudioRecitationID), ''),
    'per_page=' + IfThen(APerPage > 0, IntToStr(APerPage), ''),
    'page=' + IfThen(APage > 0, IntToStr(APage), '')
  ]);
end;

function TQuranClient.VersesInternal(const AResourcePath: string;
  const AReq: TQuranVersesRequest): TQuranVerseList;
var
  AllPages: Boolean;
  Page, PerPage: Integer;
  Data: TJSONData;
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranVerseList.Create(True);
  try
    AllPages := AReq.Page = 0;
    if AllPages then
      Page := 1
    else
      Page := AReq.Page;
    if AllPages then
    begin
      if AReq.PerPage > 0 then
        PerPage := AReq.PerPage
      else
        PerPage := QURAN_API_PER_PAGE_AUTO;
    end
    else
      PerPage := AReq.PerPage;
    repeat
      Data := DoGetJSON(AResourcePath, VersesQuery(AReq, Page, PerPage));
      try
        Arr := QJArray(ResourceMember(Data, 'verses'));
        for I := 0 to Arr.Count - 1 do
          Result.Add(QuranParseVerse(Arr.Items[I]));
        QuranParsePagination(QJPath(Data, 'pagination'), FLastPagination);
      finally
        Data.Free;
      end;
      if AllPages then
        Page := FLastPagination.NextPage;
    until (not AllPages) or (not FLastPagination.HasNextPage);
  except
    Result.Free;
    raise;
  end;
end;

function TQuranClient.VerseInternal(const AResourcePath, AQuery: string): TQuranVerse;
var
  Data: TJSONData;
begin
  Data := DoGetJSON(AResourcePath, AQuery);
  try
    if QJObject(QJPath(Data, 'verse')) = nil then
      raise EQuranError.Create('Quran.com API: no "verse" in response');
    Result := QuranParseVerse(QJPath(Data, 'verse'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.AudioFilesInternal(const AResourcePath: string): TQuranAudioFileList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON(AResourcePath, '');
  try
    Result := QuranParseAudioFiles(ResourceMember(Data, 'audio_files'));
    QuranParsePagination(QJPath(Data, 'pagination'), FLastPagination);
  finally
    Data.Free;
  end;
end;

function TQuranClient.RawText(const APath: string; const AQuery: string): string;
begin
  Result := DoGet(APath, AQuery);
end;

function TQuranClient.RawJSON(const APath: string; const AQuery: string): TJSONObject;
var
  Data: TJSONData;
begin
  Data := DoGetJSON(APath, AQuery);
  if Data.JSONType <> jtObject then
  begin
    Data.Free;
    raise EQuranError.Create('Quran.com API: response is not a JSON object');
  end;
  Result := TJSONObject(Data); // ownership moves to the caller
end;

function TQuranClient.Chapters(const ALanguage: string): TQuranChapterList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('chapters', QJBuildQuery(['language=' + LanguageParam(ALanguage)]));
  try
    Result := QuranParseChapters(ResourceMember(Data, 'chapters'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.Chapter(AID: Integer; const ALanguage: string): TQuranChapter;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('chapters/' + IntToStr(AID),
    QJBuildQuery(['language=' + LanguageParam(ALanguage)]));
  try
    Result := QuranParseChapter(ResourceMember(Data, 'chapter'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.ChapterInfo(AID: Integer; const ALanguage: string): TQuranChapterInfo;
var
  Data: TJSONData;
begin
  Data := DoGetJSON(Format('chapters/%d/info', [AID]),
    QJBuildQuery(['language=' + LanguageParam(ALanguage)]));
  try
    Result := QuranParseChapterInfo(ResourceMember(Data, 'chapter_info'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.Juzs: TQuranJuzList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('juzs', '');
  try
    Result := QuranParseJuzs(ResourceMember(Data, 'juzs'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.Mushafs: TQuranMushafList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('mushafs', '');
  try
    Result := QuranParseMushafs(ResourceMember(Data, 'mushafs'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.Languages: TQuranLanguageList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('resources/languages', '');
  try
    Result := QuranParseLanguages(ResourceMember(Data, 'languages'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.Translations(const ALanguage: string): TQuranResourceInfoList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('resources/translations',
    QJBuildQuery(['language=' + LanguageParam(ALanguage)]));
  try
    Result := QuranParseResourceInfos(ResourceMember(Data, 'translations'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.Tafsirs(const ALanguage: string): TQuranResourceInfoList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('resources/tafsirs',
    QJBuildQuery(['language=' + LanguageParam(ALanguage)]));
  try
    Result := QuranParseResourceInfos(ResourceMember(Data, 'tafsirs'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.Reciters(const ALanguage: string): TQuranReciterList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('resources/recitations',
    QJBuildQuery(['language=' + LanguageParam(ALanguage)]));
  try
    Result := QuranParseReciters(ResourceMember(Data, 'recitations'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.VerseMedia: TQuranResourceInfoList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON('resources/verse_media', '');
  try
    Result := QuranParseResourceInfos(ResourceMember(Data, 'verse_media'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.RecitationStyles: TStrings;
var
  Data: TJSONData;
  O: TJSONObject;
  I: Integer;
begin
  Result := TStringList.Create;
  try
    Data := DoGetJSON('resources/recitation_styles', '');
    try
      O := QJObject(QJPath(Data, 'recitation_styles'));
      if O <> nil then
        for I := 0 to O.Count - 1 do
          if O.Items[I].JSONType = jtString then
            Result.Add(O.Names[I] + '=' + QJUTF8ToString(O.Items[I].AsString));
    finally
      Data.Free;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TQuranClient.Verses(AChapter: Integer;
  const AReq: TQuranVersesRequest): TQuranVerseList;
begin
  Result := VersesInternal(Format('verses/by_chapter/%d', [AChapter]), AReq);
end;

function TQuranClient.VersesByPage(APage: Integer;
  const AReq: TQuranVersesRequest): TQuranVerseList;
begin
  Result := VersesInternal(Format('verses/by_page/%d', [APage]), AReq);
end;

function TQuranClient.VersesByJuz(AJuz: Integer;
  const AReq: TQuranVersesRequest): TQuranVerseList;
begin
  Result := VersesInternal(Format('verses/by_juz/%d', [AJuz]), AReq);
end;

function TQuranClient.VersesByHizb(AHizb: Integer;
  const AReq: TQuranVersesRequest): TQuranVerseList;
begin
  Result := VersesInternal(Format('verses/by_hizb/%d', [AHizb]), AReq);
end;

function TQuranClient.VersesByRubElHizb(ARubElHizb: Integer;
  const AReq: TQuranVersesRequest): TQuranVerseList;
begin
  Result := VersesInternal(Format('verses/by_rub/%d', [ARubElHizb]), AReq);
end;

function TQuranClient.VersesByManzil(AManzil: Integer;
  const AReq: TQuranVersesRequest): TQuranVerseList;
begin
  Result := VersesInternal(Format('verses/by_manzil/%d', [AManzil]), AReq);
end;

function TQuranClient.VersesByRuku(ARuku: Integer;
  const AReq: TQuranVersesRequest): TQuranVerseList;
begin
  Result := VersesInternal(Format('verses/by_ruku/%d', [ARuku]), AReq);
end;

function TQuranClient.Verse(const AVerseKey: string;
  const AReq: TQuranVersesRequest): TQuranVerse;
var
  ChapterNum, VerseNum: Integer;
begin
  QuranParseVerseKey(AVerseKey, ChapterNum, VerseNum); // validates the key
  Result := VerseInternal('verses/by_key/' + AVerseKey,
    VersesQuery(AReq, 0, 0));
end;

function TQuranClient.RandomVerse(const AReq: TQuranVersesRequest): TQuranVerse;
begin
  Result := VerseInternal('verses/random', VersesQuery(AReq, 0, 0));
end;

function TQuranClient.FullQuran(AScript: TQuranScript): TQuranVerseList;
var
  Path: string;
  Data: TJSONData;
  Arr: TJSONArray;
  I: Integer;
begin
  case AScript of
    qsUthmani: Path := 'quran/verses/uthmani';
    qsUthmaniTajweed: Path := 'quran/verses/uthmani_tajweed';
    qsImlaei: Path := 'quran/verses/imlaei';
  else
    raise EQuranError.Create('FullQuran: the script has no full-text endpoint');
  end;
  Result := TQuranVerseList.Create(True);
  try
    Data := DoGetJSON(Path, '');
    try
      Arr := QJArray(ResourceMember(Data, 'verses'));
      for I := 0 to Arr.Count - 1 do
        Result.Add(QuranParseVerse(Arr.Items[I]));
    finally
      Data.Free;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TQuranClient.FullTranslation(ATranslationID: Integer): TQuranFullTranslationList;
var
  Data: TJSONData;
begin
  Data := DoGetJSON(Format('quran/translations/%d', [ATranslationID]), '');
  try
    Result := QuranParseFullTranslations(Data);
  finally
    Data.Free;
  end;
end;

function TQuranClient.VerseText(const AVerseKey: string;
  AScript: TQuranScript): string;
var
  Req: TQuranVersesRequest;
  V: TQuranVerse;
begin
  Req := QuranVersesRequestDefault;
  Req.Script := AScript;
  V := Verse(AVerseKey, Req);
  try
    Result := V.Text(AScript);
  finally
    V.Free;
  end;
end;

function TQuranClient.VerseTranslationText(const AVerseKey: string;
  ATranslationID: Integer): string;
var
  Req: TQuranVersesRequest;
  V: TQuranVerse;
begin
  Req := QuranVersesRequestDefault;
  Req.TranslationIDs := IntToStr(ATranslationID);
  V := Verse(AVerseKey, Req);
  try
    Result := V.TranslationText(ATranslationID);
  finally
    V.Free;
  end;
end;

function TQuranClient.Tafsir(const AVerseKey: string;
  ATafsirID: Integer): TQuranTafsirContent;
var
  Data: TJSONData;
  ChapterNum, VerseNum: Integer;
begin
  QuranParseVerseKey(AVerseKey, ChapterNum, VerseNum); // validates the key
  Data := DoGetJSON(Format('tafsirs/%d/by_ayah/%s', [ATafsirID, AVerseKey]), '');
  try
    Result := QuranParseTafsirContent(Data);
  finally
    Data.Free;
  end;
end;

function TQuranClient.TafsirText(const AVerseKey: string;
  ATafsirID: Integer): string;
var
  T: TQuranTafsirContent;
begin
  T := Tafsir(AVerseKey, ATafsirID);
  try
    Result := T.Text;
  finally
    T.Free;
  end;
end;

function TQuranClient.AyahAudioURL(const AVerseKey: string;
  ARecitationID: Integer): string;
var
  Data: TJSONData;
  Arr: TJSONArray;
  ChapterNum, VerseNum: Integer;
begin
  QuranParseVerseKey(AVerseKey, ChapterNum, VerseNum); // validates the key
  Data := DoGetJSON(Format('recitations/%d/by_ayah/%s', [ARecitationID, AVerseKey]), '');
  try
    Arr := QJArray(ResourceMember(Data, 'audio_files'));
    if Arr.Count = 0 then
      raise EQuranError.Create('Quran.com API: no audio file for ' + AVerseKey);
    Result := QuranJoinAudioURL(QJStr(Arr.Items[0], 'url'));
  finally
    Data.Free;
  end;
end;

function TQuranClient.ChapterAudio(AChapter, ARecitationID: Integer): TQuranAudioFileList;
begin
  Result := AudioFilesInternal(Format('recitations/%d/by_chapter/%d',
    [ARecitationID, AChapter]));
end;

function TQuranClient.JuzAudio(AJuz, ARecitationID: Integer): TQuranAudioFileList;
begin
  Result := AudioFilesInternal(Format('recitations/%d/by_juz/%d',
    [ARecitationID, AJuz]));
end;

function TQuranClient.PageAudio(APage, ARecitationID: Integer): TQuranAudioFileList;
begin
  Result := AudioFilesInternal(Format('recitations/%d/by_page/%d',
    [ARecitationID, APage]));
end;

function TQuranClient.RubElHizbAudio(ARubElHizb, ARecitationID: Integer): TQuranAudioFileList;
begin
  Result := AudioFilesInternal(Format('recitations/%d/by_rub/%d',
    [ARecitationID, ARubElHizb]));
end;

function TQuranClient.ManzilAudio(AManzil, ARecitationID: Integer): TQuranAudioFileList;
begin
  Result := AudioFilesInternal(Format('recitations/%d/by_manzil/%d',
    [ARecitationID, AManzil]));
end;

function TQuranClient.RukuAudio(ARuku, ARecitationID: Integer): TQuranAudioFileList;
begin
  Result := AudioFilesInternal(Format('recitations/%d/by_ruku/%d',
    [ARecitationID, ARuku]));
end;

function TQuranClient.Search(const AQuery: string; const ALanguage: string;
  APage: Integer; APageSize: Integer): TQuranSearchResult;
var
  Data: TJSONData;
begin
  if AQuery = '' then
    raise EQuranError.Create('Search: the query is empty');
  Data := DoGetJSON('search', QJBuildQuery([
    'q=' + AQuery,
    'size=' + IfThen(APageSize > 0, IntToStr(APageSize), ''),
    'page=' + IfThen(APage > 0, IntToStr(APage), ''),
    'language=' + LanguageParam(ALanguage)
  ]));
  try
    Result := QuranParseSearchResult(Data);
  finally
    Data.Free;
  end;
end;

end.
