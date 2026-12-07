unit qurancomapi.types;

{
  qurancomapi - Quran.com API v4 client for Free Pascal / Lazarus.

  Typed models of the Quran.com API entities plus Quran structure helpers.

  Model classes are plain data holders. Lists own their items
  (TObjectList with OwnsObjects=True). Mapping from API JSON is done by
  the QuranParse* functions of this unit.

  All text properties are UTF-8. Arabic scripts, translations and the HTML
  markup of tafsirs / footnoted translations are kept as delivered by the
  API; use QuranStripTajweed and QuranStripHTML for plain text.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpjson, Generics.Collections,
  qurancomapi.json;

const
  { Version of this library }
  QURANCOMAPI_VERSION = '1.0.0';

  { Base URL of the Quran.com API }
  QURAN_API_URL = 'https://api.quran.com/api/v4';

  { Base URL of the verse audio CDN }
  QURAN_AUDIO_URL = 'https://verses.quran.com/';

  QURAN_CHAPTER_COUNT = 114;

  { Total number of verses of the Quran }
  QURAN_VERSE_COUNT = 6236;

  { Page size used by automatic pagination (API maximum for /verses) }
  QURAN_API_PER_PAGE_AUTO = 50;

  { Verse count of every chapter, used for verse key <-> global index math }
  QURAN_VERSE_COUNTS: array[1..QURAN_CHAPTER_COUNT] of Integer = (
    7, 286, 200, 176, 120, 165, 206, 75, 129, 109,
    123, 111, 43, 52, 99, 128, 111, 110, 98, 135,
    112, 78, 118, 64, 77, 227, 93, 88, 69, 60,
    34, 30, 73, 54, 45, 83, 182, 88, 75, 85,
    54, 53, 89, 59, 37, 35, 38, 29, 18, 45,
    60, 49, 62, 55, 78, 96, 29, 22, 24, 13,
    14, 11, 11, 18, 12, 12, 30, 52, 52, 44,
    28, 28, 20, 56, 40, 31, 50, 40, 46, 42,
    29, 19, 36, 25, 22, 17, 19, 26, 30, 20,
    15, 21, 11, 8, 8, 19, 5, 8, 8, 11,
    11, 8, 3, 9, 5, 4, 7, 3, 6, 3,
    5, 4, 5, 6
  );

type
  { Client-side errors (bad arguments, unexpected response shapes).
    Transport and API-level errors raise EQuranAPIError in qurancomapi. }
  EQuranError = class(Exception);

  { Script variant of the Arabic text delivered by the API. }
  TQuranScript = (
    { Classic Uthmani orthography (Uthmani Hafs mushaf) }
    qsUthmani,
    { Uthmani text with <tajweed> markup for recitation rules }
    qsUthmaniTajweed,
    { Simplified orthography without small marks }
    qsImlaei,
    { Simplified orthography without diacritics }
    qsImlaeiSimple
  );

  { Layout type of a mushaf. }
  TQuranMushafType = (mtUnknown, mtMadani, mtIndopak);

{ Convert '2:255' to chapter 2 verse 255; raises EQuranError on bad keys. }
procedure QuranParseVerseKey(const AVerseKey: string; out AChapter, AVerse: Integer);

{ Inverse of QuranParseVerseKey. }
function QuranVerseKey(AChapter, AVerse: Integer): string;

{ 1..6236 -> '1:1'..'114:6'; raises EQuranError out of range. }
function QuranGlobalIndexToVerseKey(AGlobalIndex: Integer): string;

{ '1:1'..'114:6' -> 1..6236; raises EQuranError on bad keys. }
function QuranVerseKeyToGlobalIndex(const AVerseKey: string): Integer;

{ API verse field of a script: text_uthmani, text_uthmani_tajweed, ... }
function QuranScriptField(AScript: TQuranScript): string;

{ Relative audio paths returned by the API ('Alafasy/mp3/001001.mp3') are
  resolved against QURAN_AUDIO_URL; absolute URLs are returned unchanged. }
function QuranJoinAudioURL(const AURL: string): string;

{ Remove <tajweed class="..."> markup, keeping the tagged characters. }
function QuranStripTajweed(const AText: string): string;

{ Remove <sup ...>...</sup> elements (translation footnotes) with their
  content, then strip remaining tags keeping their content. }
function QuranStripHTML(const AText: string): string;

type
  { Translated (localized) display name as returned for many resources. }
  TQuranTranslatedName = class
  public
    Name: string;
    LanguageName: string;
  end;

  TQuranChapter = class
  public
    ID: Integer;
    { 'makkah' or 'madinah' }
    RevelationPlace: string;
    RevelationOrder: Integer;
    { True when Bismillah is not part of the first verse of this chapter }
    BismillahPre: Boolean;
    NameSimple: string;
    NameComplex: string;
    NameArabic: string;
    VersesCount: Integer;
    { Range of mushaf pages covered by the chapter }
    FirstPage: Integer;
    LastPage: Integer;
    TranslatedName: TQuranTranslatedName;
    constructor Create;
    destructor Destroy; override;
  end;

  TQuranChapterList = specialize TObjectList<TQuranChapter>;

  { Intro text of a chapter (content depends on the requested language). }
  TQuranChapterInfo = class
  public
    ID: Integer;
    ChapterID: Integer;
    LanguageName: string;
    ShortText: string;
    { May contain HTML }
    Text: string;
    Source: string;
  end;

  { Pagination block of list endpoints. }
  TQuranPagination = class
  public
    PerPage: Integer;
    CurrentPage: Integer;
    { 0 when there is no next page }
    NextPage: Integer;
    TotalPages: Integer;
    TotalRecords: Integer;
    function HasNextPage: Boolean;
  end;

  { Translation / transliteration of a single word. }
  TQuranWordTranslation = class
  public
    Text: string;
    LanguageName: string;
  end;

  { One word of a verse (words=true). char_type_name is 'word' for actual
    words and 'end' / 'pause' for punctuation markers. }
  TQuranWord = class
  public
    ID: Integer;
    Position: Integer;
    CharTypeName: string;
    { Script text requested through word_fields }
    Text: string;
    UthmaniText: string;
    LineNumber: Integer;
    PageNumber: Integer;
    { Relative path on the audio CDN, see AudioAbsoluteURL }
    AudioURL: string;
    Translation: TQuranWordTranslation;
    Transliteration: TQuranWordTranslation;
    function AudioAbsoluteURL: string;
    constructor Create;
    destructor Destroy; override;
  end;

  TQuranWordList = specialize TObjectList<TQuranWord>;

  { One word timing segment; milliseconds are commonly in items 1 and 2 }
  TQuranSegment = array of Int64;

  { Per-verse audio of a recitation (audio=<recitation_id>). }
  TQuranVerseAudio = class
  public
    { URL as returned by the API, often relative to QURAN_AUDIO_URL }
    URL: string;
    { Word timing segments as delivered, each [word_position, word_index,
      start_ms, end_ms]. See SegmentStartMS / SegmentEndMS. }
    Segments: array of TQuranSegment;
    function AudioAbsoluteURL: string;
    function SegmentCount: Integer;
    function SegmentStartMS(ASegment: Integer): Int64;
    function SegmentEndMS(ASegment: Integer): Int64;
  end;

  { A translation embedded into a verse (translations=<ids>). }
  TQuranVerseTranslation = class
  public
    RowID: Integer;
    ResourceID: Integer;
    { May contain <sup foot_note=...> footnote markup }
    Text: string;
  end;

  TQuranVerseTranslationList = specialize TObjectList<TQuranVerseTranslation>;

  { A verse of the Quran with its position metadata and optional
    words / translations / audio, depending on the request. }
  TQuranVerse = class
  public
    ID: Integer;
    VerseNumber: Integer;
    { 'chapter:verse', e.g. '2:255' }
    VerseKey: string;
    ChapterID: Integer;
    JuzNumber: Integer;
    HizbNumber: Integer;
    RubElHizbNumber: Integer;
    RukuNumber: Integer;
    ManzilNumber: Integer;
    { 0 when the verse has no sajdah }
    SajdahNumber: Integer;
    PageNumber: Integer;
    UthmaniText: string;
    UthmaniTajweedText: string;
    ImlaeiText: string;
    ImlaeiSimpleText: string;
    Words: TQuranWordList;
    Translations: TQuranVerseTranslationList;
    Audio: TQuranVerseAudio;
    { Text of the requested script; empty when not fetched }
    function Text(AScript: TQuranScript): string;
    { Text of an embedded translation, '' when that id was not fetched }
    function TranslationText(AResourceID: Integer): string;
    constructor Create;
    destructor Destroy; override;
  end;

  TQuranVerseList = specialize TObjectList<TQuranVerse>;

  { Recitation (a reciter with a style). }
  TQuranReciter = class
  public
    ID: Integer;
    Name: string;
    Style: string;
    TranslatedName: TQuranTranslatedName;
    constructor Create;
    destructor Destroy; override;
  end;

  TQuranReciterList = specialize TObjectList<TQuranReciter>;

  { Listing entry of translations, tafsirs and verse media. }
  TQuranResourceInfo = class
  public
    ID: Integer;
    Name: string;
    AuthorName: string;
    Slug: string;
    LanguageName: string;
    TranslatedName: TQuranTranslatedName;
    constructor Create;
    destructor Destroy; override;
  end;

  TQuranResourceInfoList = specialize TObjectList<TQuranResourceInfo>;

  TQuranLanguage = class
  public
    ID: Integer;
    Name: string;
    ISOCode: string;
    NativeName: string;
    { 'ltr' or 'rtl' }
    Direction: string;
    TranslationsCount: Integer;
    TranslatedName: TQuranTranslatedName;
    constructor Create;
    destructor Destroy; override;
  end;

  TQuranLanguageList = specialize TObjectList<TQuranLanguage>;

  { A juz with its verse ranges per chapter. }
  TQuranJuz = class
  public
    ID: Integer;
    JuzNumber: Integer;
    FirstVerseID: Integer;
    LastVerseID: Integer;
    VersesCount: Integer;
    constructor Create;
    destructor Destroy; override;
    { Chapter number -> verse range ('2' -> '142-252') }
    function VerseMapping: TStrings;
    { Verse range of AChapter inside this juz, '' when absent }
    function VerseRange(AChapter: Integer): string;
  private
    FMapping: TStringList;
  end;

  TQuranJuzList = specialize TObjectList<TQuranJuz>;

  { A mushaf layout of the API. }
  TQuranMushaf = class
  public
    ID: Integer;
    Name: string;
    PagesCount: Integer;
    LinesPerPage: Integer;
    MushafType: TQuranMushafType;
    Font: string;
    QiratID: Integer;
    QiratName: string;
  end;

  TQuranMushafList = specialize TObjectList<TQuranMushaf>;

  { Full-surah or per-verse audio file of a recitation. }
  TQuranAudioFile = class
  public
    VerseKey: string;
    { URL as returned by the API, often relative to QURAN_AUDIO_URL }
    URL: string;
    function AudioAbsoluteURL: string;
  end;

  TQuranAudioFileList = specialize TObjectList<TQuranAudioFile>;

  { Highlighted word of a search hit. }
  TQuranSearchWord = class
  public
    CharType: string;
    Text: string;
    Highlight: Boolean;
  end;

  TQuranSearchWordList = specialize TObjectList<TQuranSearchWord>;

  { One verse found by a search. }
  TQuranSearchHit = class
  public
    VerseKey: string;
    VerseID: Integer;
    { Verse text, typically Uthmani }
    Text: string;
    Highlight: Boolean;
    Words: TQuranSearchWordList;
    constructor Create;
    destructor Destroy; override;
  end;

  TQuranSearchHitList = specialize TObjectList<TQuranSearchHit>;

  { Result of a search query. }
  TQuranSearchResult = class
  public
    Query: string;
    TotalResults: Integer;
    CurrentPage: Integer;
    TotalPages: Integer;
    Hits: TQuranSearchHitList;
    constructor Create;
    destructor Destroy; override;
  end;

  { Tafsir content of one ayah (tafsirs/<id>/by_ayah/<key>). }
  TQuranTafsirContent = class
  public
    ResourceID: Integer;
    ResourceName: string;
    LanguageID: Integer;
    Slug: string;
    Name: string;
    { HTML text }
    Text: string;
  end;

  { One verse of a full-Quran translation dump (quran/translations/<id>).
    VerseKey is derived from the position in the dump. }
  TQuranFullTranslation = class
  public
    ResourceID: Integer;
    VerseKey: string;
    Text: string;
  end;

  TQuranFullTranslationList = specialize TObjectList<TQuranFullTranslation>;

function QuranParseTranslatedName(AValue: TJSONData): TQuranTranslatedName;
function QuranParseChapter(AValue: TJSONData): TQuranChapter;
function QuranParseChapters(AValue: TJSONData): TQuranChapterList;
function QuranParseChapterInfo(AValue: TJSONData): TQuranChapterInfo;
{ Fill ATarget from a pagination object and return it. }
function QuranParsePagination(AValue: TJSONData; ATarget: TQuranPagination): TQuranPagination;
function QuranParseWord(AValue: TJSONData): TQuranWord;
function QuranParseVerseAudio(AValue: TJSONData): TQuranVerseAudio;
function QuranParseVerse(AValue: TJSONData): TQuranVerse;
function QuranParseVerses(AValue: TJSONData): TQuranVerseList;
function QuranParseReciter(AValue: TJSONData): TQuranReciter;
function QuranParseReciters(AValue: TJSONData): TQuranReciterList;
{ For translations, tafsirs and verse media listings. }
function QuranParseResourceInfo(AValue: TJSONData): TQuranResourceInfo;
function QuranParseResourceInfos(AValue: TJSONData): TQuranResourceInfoList;
function QuranParseLanguage(AValue: TJSONData): TQuranLanguage;
function QuranParseLanguages(AValue: TJSONData): TQuranLanguageList;
function QuranParseJuz(AValue: TJSONData): TQuranJuz;
function QuranParseJuzs(AValue: TJSONData): TQuranJuzList;
function QuranParseMushaf(AValue: TJSONData): TQuranMushaf;
function QuranParseMushafs(AValue: TJSONData): TQuranMushafList;
function QuranParseAudioFiles(AValue: TJSONData): TQuranAudioFileList;
{ AValue is the object holding the "search" member. }
function QuranParseSearchResult(AValue: TJSONData): TQuranSearchResult;
{ AValue is the object holding the "tafsir" member. }
function QuranParseTafsirContent(AValue: TJSONData): TQuranTafsirContent;
{ AValue is the object holding the "translations" member of a full dump. }
function QuranParseFullTranslations(AValue: TJSONData): TQuranFullTranslationList;

implementation

procedure QuranParseVerseKey(const AVerseKey: string; out AChapter, AVerse: Integer);
var
  P, C, V: Integer;
begin
  P := Pos(':', AVerseKey);
  if (P = 0) or not TryStrToInt(Copy(AVerseKey, 1, P - 1), C) or
     not TryStrToInt(Copy(AVerseKey, P + 1, MaxInt), V) then
    raise EQuranError.CreateFmt('Malformed verse key "%s"', [AVerseKey]);
  if (C < 1) or (C > QURAN_CHAPTER_COUNT) or (V < 1) or (V > QURAN_VERSE_COUNTS[C]) then
    raise EQuranError.CreateFmt('Verse key "%s" is out of range', [AVerseKey]);
  AChapter := C;
  AVerse := V;
end;

function QuranVerseKey(AChapter, AVerse: Integer): string;
begin
  if (AChapter < 1) or (AChapter > QURAN_CHAPTER_COUNT) or (AVerse < 1) or
     (AVerse > QURAN_VERSE_COUNTS[AChapter]) then
    raise EQuranError.CreateFmt('Verse %d:%d is out of range', [AChapter, AVerse]);
  Result := IntToStr(AChapter) + ':' + IntToStr(AVerse);
end;

function QuranGlobalIndexToVerseKey(AGlobalIndex: Integer): string;
var
  I, Rest: Integer;
begin
  if (AGlobalIndex < 1) or (AGlobalIndex > QURAN_VERSE_COUNT) then
    raise EQuranError.CreateFmt('Global verse index %d is out of range 1..%d',
      [AGlobalIndex, QURAN_VERSE_COUNT]);
  Rest := AGlobalIndex;
  I := 1;
  while Rest > QURAN_VERSE_COUNTS[I] do
  begin
    Dec(Rest, QURAN_VERSE_COUNTS[I]);
    Inc(I);
  end;
  Result := QuranVerseKey(I, Rest);
end;

function QuranVerseKeyToGlobalIndex(const AVerseKey: string): Integer;
var
  I, C, V: Integer;
begin
  QuranParseVerseKey(AVerseKey, C, V);
  Result := V;
  for I := 1 to C - 1 do
    Result := Result + QURAN_VERSE_COUNTS[I];
end;

function QuranScriptField(AScript: TQuranScript): string;
begin
  case AScript of
    qsUthmani: Result := 'text_uthmani';
    qsUthmaniTajweed: Result := 'text_uthmani_tajweed';
    qsImlaei: Result := 'text_imlaei';
    qsImlaeiSimple: Result := 'text_imlaei_simple';
  end;
end;

function QuranJoinAudioURL(const AURL: string): string;
begin
  Result := AURL;
  if Result = '' then
    Exit;
  if Pos('://', Result) > 0 then
    Exit;
  Result := QURAN_AUDIO_URL + Result;
end;

function QuranStripTajweed(const AText: string): string;
var
  I, L: Integer;
  InTag: Boolean;
begin
  Result := '';
  InTag := False;
  L := Length(AText);
  I := 1;
  while I <= L do
  begin
    if InTag then
    begin
      if AText[I] = '>' then
        InTag := False;
    end
    else if AText[I] = '<' then
      InTag := True
    else
      Result := Result + AText[I];
    Inc(I);
  end;
end;

function QuranStripHTML(const AText: string): string;
var
  I, L, P, Q: Integer;
  S: string;
  InTag: Boolean;

  function FindTagEnd(const AFrom: Integer): Integer;
  var
    J: Integer;
  begin
    Result := 0;
    for J := AFrom to L do
      if AText[J] = '>' then
        Exit(J);
  end;

begin
  // 1) Drop <sup ...>...</sup> elements with content (translation footnotes)
  S := '';
  I := 1;
  L := Length(AText);
  while I <= L do
  begin
    if (AText[I] = '<') and (Copy(AText, I, 4) = '<sup') then
    begin
      P := FindTagEnd(I + 1);
      if P = 0 then
        Break;
      Q := Pos('</sup>', Copy(AText, P + 1, MaxInt));
      if Q = 0 then
        Break;
      I := P + Q + Length('</sup>');
    end
    else
    begin
      S := S + AText[I];
      Inc(I);
    end;
  end;
  // 2) Strip remaining tags, keep their content
  Result := '';
  InTag := False;
  L := Length(S);
  I := 1;
  while I <= L do
  begin
    if InTag then
    begin
      if S[I] = '>' then
        InTag := False;
    end
    else if S[I] = '<' then
      InTag := True
    else
      Result := Result + S[I];
    Inc(I);
  end;
end;

function QuranParseTranslatedName(AValue: TJSONData): TQuranTranslatedName;
begin
  Result := TQuranTranslatedName.Create;
  Result.Name := QJStr(AValue, 'name');
  Result.LanguageName := QJStr(AValue, 'language_name');
end;

function QuranParseChapter(AValue: TJSONData): TQuranChapter;
var
  Pages: TJSONArray;
  TN: TJSONObject;
begin
  Result := TQuranChapter.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.RevelationPlace := QJStr(AValue, 'revelation_place');
  Result.RevelationOrder := QJInt(AValue, 'revelation_order');
  Result.BismillahPre := QJBool(AValue, 'bismillah_pre');
  Result.NameSimple := QJStr(AValue, 'name_simple');
  Result.NameComplex := QJStr(AValue, 'name_complex');
  Result.NameArabic := QJStr(AValue, 'name_arabic');
  Result.VersesCount := QJInt(AValue, 'verses_count');
  Pages := QJArray(QJPath(AValue, 'pages'));
  if (Pages <> nil) and (Pages.Count >= 2) then
  begin
    Result.FirstPage := Pages.Integers[0];
    Result.LastPage := Pages.Integers[1];
  end;
  TN := QJObject(QJPath(AValue, 'translated_name'));
  if TN <> nil then
  begin
    Result.TranslatedName.Name := QJStr(TN, 'name');
    Result.TranslatedName.LanguageName := QJStr(TN, 'language_name');
  end;
end;

function QuranParseChapters(AValue: TJSONData): TQuranChapterList;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranChapterList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
    Result.Add(QuranParseChapter(Arr.Items[I]));
end;

function QuranParseChapterInfo(AValue: TJSONData): TQuranChapterInfo;
begin
  Result := TQuranChapterInfo.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.ChapterID := QJInt(AValue, 'chapter_id');
  Result.LanguageName := QJStr(AValue, 'language_name');
  Result.ShortText := QJStr(AValue, 'short_text');
  Result.Text := QJStr(AValue, 'text');
  Result.Source := QJStr(AValue, 'source');
end;

function QuranParsePagination(AValue: TJSONData; ATarget: TQuranPagination): TQuranPagination;
begin
  Result := ATarget;
  if ATarget = nil then
    Exit;
  ATarget.PerPage := QJInt(AValue, 'per_page');
  ATarget.CurrentPage := QJInt(AValue, 'current_page');
  ATarget.NextPage := QJInt(AValue, 'next_page');
  ATarget.TotalPages := QJInt(AValue, 'total_pages');
  ATarget.TotalRecords := QJInt(AValue, 'total_records');
end;

function QuranParseWord(AValue: TJSONData): TQuranWord;
begin
  Result := TQuranWord.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.Position := QJInt(AValue, 'position');
  Result.CharTypeName := QJStr(AValue, 'char_type_name');
  Result.Text := QJStr(AValue, 'text');
  Result.UthmaniText := QJStr(AValue, 'text_uthmani');
  Result.LineNumber := QJInt(AValue, 'line_number');
  Result.PageNumber := QJInt(AValue, 'page_number');
  Result.AudioURL := QJStr(AValue, 'audio_url');
  if QJObject(QJPath(AValue, 'translation')) <> nil then
  begin
    Result.Translation := TQuranWordTranslation.Create;
    Result.Translation.Text := QJStrPath(AValue, 'translation.text');
    Result.Translation.LanguageName := QJStrPath(AValue, 'translation.language_name');
  end;
  if QJObject(QJPath(AValue, 'transliteration')) <> nil then
  begin
    Result.Transliteration := TQuranWordTranslation.Create;
    Result.Transliteration.Text := QJStrPath(AValue, 'transliteration.text');
    Result.Transliteration.LanguageName := QJStrPath(AValue, 'transliteration.language_name');
  end;
end;

function QuranParseVerseAudio(AValue: TJSONData): TQuranVerseAudio;
var
  Arr, Inner: TJSONArray;
  I, J: Integer;
begin
  Result := TQuranVerseAudio.Create;
  Result.URL := QJStr(AValue, 'url');
  Arr := QJArray(QJPath(AValue, 'segments'));
  if Arr = nil then
    Exit;
  SetLength(Result.Segments, Arr.Count);
  for I := 0 to Arr.Count - 1 do
  begin
    Inner := QJArray(Arr.Items[I]);
    if Inner = nil then
      Continue;
    SetLength(Result.Segments[I], Inner.Count);
    for J := 0 to Inner.Count - 1 do
      if Inner.Items[J].JSONType = jtNumber then
        Result.Segments[I][J] := Inner.Items[J].AsInt64;
  end;
end;

function QuranParseVerse(AValue: TJSONData): TQuranVerse;
var
  Arr: TJSONArray;
  I: Integer;
  C: Integer;
  T: TQuranVerseTranslation;
begin
  Result := TQuranVerse.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.VerseNumber := QJInt(AValue, 'verse_number');
  Result.VerseKey := QJStr(AValue, 'verse_key');
  if (Result.VerseKey <> '') and TryStrToInt(Copy(Result.VerseKey, 1,
      Pos(':', Result.VerseKey + ':') - 1), C) then
    Result.ChapterID := C;
  if QJInt(AValue, 'chapter_id') > 0 then
    Result.ChapterID := QJInt(AValue, 'chapter_id');
  Result.JuzNumber := QJInt(AValue, 'juz_number');
  Result.HizbNumber := QJInt(AValue, 'hizb_number');
  Result.RubElHizbNumber := QJInt(AValue, 'rub_el_hizb_number');
  Result.RukuNumber := QJInt(AValue, 'ruku_number');
  Result.ManzilNumber := QJInt(AValue, 'manzil_number');
  Result.SajdahNumber := QJInt(AValue, 'sajdah_number');
  Result.PageNumber := QJInt(AValue, 'page_number');
  Result.UthmaniText := QJStr(AValue, 'text_uthmani');
  Result.UthmaniTajweedText := QJStr(AValue, 'text_uthmani_tajweed');
  Result.ImlaeiText := QJStr(AValue, 'text_imlaei');
  Result.ImlaeiSimpleText := QJStr(AValue, 'text_imlaei_simple');
  Arr := QJArray(QJPath(AValue, 'words'));
  if Arr <> nil then
    for I := 0 to Arr.Count - 1 do
      Result.Words.Add(QuranParseWord(Arr.Items[I]));
  Arr := QJArray(QJPath(AValue, 'translations'));
  if Arr <> nil then
    for I := 0 to Arr.Count - 1 do
    begin
      T := TQuranVerseTranslation.Create;
      T.RowID := QJInt(Arr.Items[I], 'id');
      T.ResourceID := QJInt(Arr.Items[I], 'resource_id');
      T.Text := QJStr(Arr.Items[I], 'text');
      Result.Translations.Add(T);
    end;
  if QJObject(QJPath(AValue, 'audio')) <> nil then
    Result.Audio := QuranParseVerseAudio(QJPath(AValue, 'audio'));
end;

function QuranParseVerses(AValue: TJSONData): TQuranVerseList;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranVerseList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
    Result.Add(QuranParseVerse(Arr.Items[I]));
end;

function QuranParseReciter(AValue: TJSONData): TQuranReciter;
var
  TN: TJSONObject;
begin
  Result := TQuranReciter.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.Name := QJStr(AValue, 'reciter_name');
  Result.Style := QJStr(AValue, 'style');
  TN := QJObject(QJPath(AValue, 'translated_name'));
  if TN <> nil then
  begin
    Result.TranslatedName.Name := QJStr(TN, 'name');
    Result.TranslatedName.LanguageName := QJStr(TN, 'language_name');
  end;
end;

function QuranParseReciters(AValue: TJSONData): TQuranReciterList;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranReciterList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
    Result.Add(QuranParseReciter(Arr.Items[I]));
end;

function QuranParseResourceInfo(AValue: TJSONData): TQuranResourceInfo;
var
  TN: TJSONObject;
begin
  Result := TQuranResourceInfo.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.Name := QJStr(AValue, 'name');
  Result.AuthorName := QJStr(AValue, 'author_name');
  Result.Slug := QJStr(AValue, 'slug');
  Result.LanguageName := QJStr(AValue, 'language_name');
  TN := QJObject(QJPath(AValue, 'translated_name'));
  if TN <> nil then
  begin
    Result.TranslatedName.Name := QJStr(TN, 'name');
    Result.TranslatedName.LanguageName := QJStr(TN, 'language_name');
  end;
end;

function QuranParseResourceInfos(AValue: TJSONData): TQuranResourceInfoList;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranResourceInfoList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
    Result.Add(QuranParseResourceInfo(Arr.Items[I]));
end;

function QuranParseLanguage(AValue: TJSONData): TQuranLanguage;
var
  TN: TJSONObject;
begin
  Result := TQuranLanguage.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.Name := QJStr(AValue, 'name');
  Result.ISOCode := QJStr(AValue, 'iso_code');
  Result.NativeName := QJStr(AValue, 'native_name');
  Result.Direction := QJStr(AValue, 'direction');
  Result.TranslationsCount := QJInt(AValue, 'translations_count');
  TN := QJObject(QJPath(AValue, 'translated_name'));
  if TN <> nil then
  begin
    Result.TranslatedName.Name := QJStr(TN, 'name');
    Result.TranslatedName.LanguageName := QJStr(TN, 'language_name');
  end;
end;

function QuranParseLanguages(AValue: TJSONData): TQuranLanguageList;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranLanguageList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
    Result.Add(QuranParseLanguage(Arr.Items[I]));
end;

function QuranParseJuz(AValue: TJSONData): TQuranJuz;
var
  Mapping: TJSONObject;
  I: Integer;
begin
  Result := TQuranJuz.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.JuzNumber := QJInt(AValue, 'juz_number');
  Result.FirstVerseID := QJInt(AValue, 'first_verse_id');
  Result.LastVerseID := QJInt(AValue, 'last_verse_id');
  Result.VersesCount := QJInt(AValue, 'verses_count');
  Mapping := QJObject(QJPath(AValue, 'verse_mapping'));
  if Mapping <> nil then
    for I := 0 to Mapping.Count - 1 do
      if Mapping.Items[I].JSONType = jtString then
        Result.VerseMapping.Add(Mapping.Names[I] + '=' +
          QJUTF8ToString(Mapping.Items[I].AsString));
end;

function QuranParseJuzs(AValue: TJSONData): TQuranJuzList;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranJuzList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
    Result.Add(QuranParseJuz(Arr.Items[I]));
end;

function QuranParseMushaf(AValue: TJSONData): TQuranMushaf;
var
  Kind: string;
begin
  Result := TQuranMushaf.Create;
  Result.ID := QJInt(AValue, 'id');
  Result.Name := QJStr(AValue, 'name');
  Result.PagesCount := QJInt(AValue, 'pages_count');
  Result.LinesPerPage := QJInt(AValue, 'lines_per_page');
  Kind := QJStr(AValue, 'mushaf_type');
  if Kind = 'madani' then
    Result.MushafType := mtMadani
  else if Kind = 'indopak' then
    Result.MushafType := mtIndopak
  else
    Result.MushafType := mtUnknown;
  Result.Font := QJStr(AValue, 'font');
  Result.QiratID := QJInt(QJPath(AValue, 'qirat'), 'id');
  Result.QiratName := QJStr(QJPath(AValue, 'qirat'), 'name');
end;

function QuranParseMushafs(AValue: TJSONData): TQuranMushafList;
var
  Arr: TJSONArray;
  I: Integer;
begin
  Result := TQuranMushafList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
    Result.Add(QuranParseMushaf(Arr.Items[I]));
end;

function QuranParseAudioFiles(AValue: TJSONData): TQuranAudioFileList;
var
  Arr: TJSONArray;
  I: Integer;
  F: TQuranAudioFile;
begin
  Result := TQuranAudioFileList.Create(True);
  Arr := QJArray(AValue);
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
  begin
    F := TQuranAudioFile.Create;
    F.VerseKey := QJStr(Arr.Items[I], 'verse_key');
    F.URL := QJStr(Arr.Items[I], 'url');
    Result.Add(F);
  end;
end;

function QuranParseSearchResult(AValue: TJSONData): TQuranSearchResult;
var
  Arr, WordsArr: TJSONArray;
  I, J: Integer;
  Hit: TQuranSearchHit;
  W: TQuranSearchWord;
  Search: TJSONObject;
begin
  Result := TQuranSearchResult.Create;
  Search := QJObject(QJPath(AValue, 'search'));
  Arr := QJArray(QJPath(AValue, 'search.results'));
  if (Search = nil) or (Arr = nil) then
    Exit;
  Result.Query := QJStr(Search, 'query');
  Result.TotalResults := QJInt(Search, 'total_results');
  Result.CurrentPage := QJInt(Search, 'current_page');
  Result.TotalPages := QJInt(Search, 'total_pages');
  for I := 0 to Arr.Count - 1 do
  begin
    Hit := TQuranSearchHit.Create;
    Hit.VerseKey := QJStr(Arr.Items[I], 'verse_key');
    Hit.VerseID := QJInt(Arr.Items[I], 'verse_id');
    Hit.Text := QJStr(Arr.Items[I], 'text');
    Hit.Highlight := QJBool(Arr.Items[I], 'highlighted');
    WordsArr := QJArray(QJPath(Arr.Items[I], 'words'));
    if WordsArr <> nil then
      for J := 0 to WordsArr.Count - 1 do
      begin
        W := TQuranSearchWord.Create;
        W.CharType := QJStr(WordsArr.Items[J], 'char_type');
        W.Text := QJStr(WordsArr.Items[J], 'text');
        W.Highlight := QJBool(WordsArr.Items[J], 'highlight');
        Hit.Words.Add(W);
      end;
    Result.Hits.Add(Hit);
  end;
end;

function QuranParseTafsirContent(AValue: TJSONData): TQuranTafsirContent;
var
  O: TJSONObject;
begin
  Result := TQuranTafsirContent.Create;
  O := QJObject(QJPath(AValue, 'tafsir'));
  if O = nil then
    Exit;
  Result.ResourceID := QJInt(O, 'resource_id');
  Result.ResourceName := QJStr(O, 'resource_name');
  Result.LanguageID := QJInt(O, 'language_id');
  Result.Slug := QJStr(O, 'slug');
  Result.Name := QJStrPath(O, 'translated_name.name');
  Result.Text := QJStr(O, 'text');
end;

function QuranParseFullTranslations(AValue: TJSONData): TQuranFullTranslationList;
var
  Arr: TJSONArray;
  I: Integer;
  T: TQuranFullTranslation;
begin
  Result := TQuranFullTranslationList.Create(True);
  Arr := QJArray(QJPath(AValue, 'translations'));
  if Arr = nil then
    Exit;
  for I := 0 to Arr.Count - 1 do
  begin
    T := TQuranFullTranslation.Create;
    T.ResourceID := QJInt(Arr.Items[I], 'resource_id');
    T.Text := QJStr(Arr.Items[I], 'text');
    if I + 1 <= QURAN_VERSE_COUNT then
      T.VerseKey := QuranGlobalIndexToVerseKey(I + 1);
    Result.Add(T);
  end;
end;

{ TQuranChapter }

constructor TQuranChapter.Create;
begin
  inherited Create;
  TranslatedName := TQuranTranslatedName.Create;
end;

destructor TQuranChapter.Destroy;
begin
  FreeAndNil(TranslatedName);
  inherited Destroy;
end;

{ TQuranPagination }

function TQuranPagination.HasNextPage: Boolean;
begin
  Result := NextPage > 0;
end;

{ TQuranWord }

constructor TQuranWord.Create;
begin
  inherited Create;
end;

destructor TQuranWord.Destroy;
begin
  FreeAndNil(Translation);
  FreeAndNil(Transliteration);
  inherited Destroy;
end;

function TQuranWord.AudioAbsoluteURL: string;
begin
  Result := QuranJoinAudioURL(AudioURL);
end;

{ TQuranVerseAudio }

function TQuranVerseAudio.AudioAbsoluteURL: string;
begin
  Result := QuranJoinAudioURL(URL);
end;

function TQuranVerseAudio.SegmentCount: Integer;
begin
  Result := Length(Segments);
end;

function TQuranVerseAudio.SegmentStartMS(ASegment: Integer): Int64;
begin
  Result := 0;
  if (ASegment >= 0) and (ASegment < Length(Segments)) and
     (Length(Segments[ASegment]) > 2) then
    Result := Segments[ASegment][2];
end;

function TQuranVerseAudio.SegmentEndMS(ASegment: Integer): Int64;
begin
  Result := 0;
  if (ASegment >= 0) and (ASegment < Length(Segments)) and
     (Length(Segments[ASegment]) > 3) then
    Result := Segments[ASegment][3];
end;

{ TQuranVerse }

constructor TQuranVerse.Create;
begin
  inherited Create;
  Words := TQuranWordList.Create(True);
  Translations := TQuranVerseTranslationList.Create(True);
end;

destructor TQuranVerse.Destroy;
begin
  FreeAndNil(Words);
  FreeAndNil(Translations);
  FreeAndNil(Audio);
  inherited Destroy;
end;

function TQuranVerse.Text(AScript: TQuranScript): string;
begin
  case AScript of
    qsUthmani: Result := UthmaniText;
    qsUthmaniTajweed: Result := UthmaniTajweedText;
    qsImlaei: Result := ImlaeiText;
    qsImlaeiSimple: Result := ImlaeiSimpleText;
  else
    Result := '';
  end;
end;

function TQuranVerse.TranslationText(AResourceID: Integer): string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to Translations.Count - 1 do
    if Translations[I].ResourceID = AResourceID then
      Exit(Translations[I].Text);
end;

{ TQuranReciter }

constructor TQuranReciter.Create;
begin
  inherited Create;
  TranslatedName := TQuranTranslatedName.Create;
end;

destructor TQuranReciter.Destroy;
begin
  FreeAndNil(TranslatedName);
  inherited Destroy;
end;

{ TQuranResourceInfo }

constructor TQuranResourceInfo.Create;
begin
  inherited Create;
  TranslatedName := TQuranTranslatedName.Create;
end;

destructor TQuranResourceInfo.Destroy;
begin
  FreeAndNil(TranslatedName);
  inherited Destroy;
end;

{ TQuranLanguage }

constructor TQuranLanguage.Create;
begin
  inherited Create;
  TranslatedName := TQuranTranslatedName.Create;
end;

destructor TQuranLanguage.Destroy;
begin
  FreeAndNil(TranslatedName);
  inherited Destroy;
end;

{ TQuranJuz }

constructor TQuranJuz.Create;
begin
  inherited Create;
  FMapping := TStringList.Create;
end;

destructor TQuranJuz.Destroy;
begin
  FreeAndNil(FMapping);
  inherited Destroy;
end;

function TQuranJuz.VerseMapping: TStrings;
begin
  Result := FMapping;
end;

function TQuranJuz.VerseRange(AChapter: Integer): string;
begin
  Result := FMapping.Values[IntToStr(AChapter)];
end;

{ TQuranAudioFile }

function TQuranAudioFile.AudioAbsoluteURL: string;
begin
  Result := QuranJoinAudioURL(URL);
end;

{ TQuranSearchHit }

constructor TQuranSearchHit.Create;
begin
  inherited Create;
  Words := TQuranSearchWordList.Create(True);
end;

destructor TQuranSearchHit.Destroy;
begin
  FreeAndNil(Words);
  inherited Destroy;
end;

{ TQuranSearchResult }

constructor TQuranSearchResult.Create;
begin
  inherited Create;
  Hits := TQuranSearchHitList.Create(True);
end;

destructor TQuranSearchResult.Destroy;
begin
  FreeAndNil(Hits);
  inherited Destroy;
end;

end.
