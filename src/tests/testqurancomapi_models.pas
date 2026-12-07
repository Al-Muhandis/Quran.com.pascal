unit testqurancomapi_models;

{
  Offline tests of qurancomapi: JSON helpers, query building, verse key
  math, text stripping and model mapping over captured API fixtures.
  No network access is used.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpjson, jsonparser,
  qurancomapi.types, qurancomapi.json;

type

  { TTestQuranComAPIModels }

  TTestQuranComAPIModels = class(TTestCase)
  private
    FOutChapter: Integer;
    FOutVerse: Integer;
    procedure FailOnBadVerseKey;
  published
    procedure JSONHelpers;
    procedure EncodeQueryValue;
    procedure BuildQuery;
    procedure VerseCountsTable;
    procedure VerseKeyHelpers;
    procedure StripTajweed;
    procedure StripHTML;
    procedure JoinAudioURL;
    procedure ChapterMapping;
    procedure PaginationMapping;
    procedure VerseMapping;
    procedure JuzMapping;
    procedure MushafMapping;
    procedure SearchMapping;
    procedure TafsirMapping;
    procedure FullTranslationKeys;
  end;

implementation

const
  FixtureChapters =
    '[' +
    '{"id":1,"revelation_place":"makkah","revelation_order":5,"bismillah_pre":false,' +
    '"name_simple":"Al-Fatihah","name_complex":"Al-Fatihah","name_arabic":"name_arabic_1",' +
    '"verses_count":7,"pages":[1,1],' +
    '"translated_name":{"language_name":"russian","name":"Otkrivayushchaya Koran"}},' +
    '{"id":2,"revelation_place":"madinah","revelation_order":87,"bismillah_pre":true,' +
    '"name_simple":"Al-Baqarah","name_complex":"Al-Baqarah","name_arabic":"name_arabic_2",' +
    '"verses_count":286,"pages":[2,49],' +
    '"translated_name":{"language_name":"russian","name":"Korova"}}' +
    ']';

  FixturePagination =
    '{"per_page":50,"current_page":2,"next_page":3,"total_pages":6,"total_records":286}';

  FixtureVerse =
    '{' +
    '"id":262,"verse_number":255,"verse_key":"2:255","hizb_number":5,' +
    '"rub_el_hizb_number":17,"ruku_number":35,"manzil_number":1,' +
    '"sajdah_number":null,' +
    '"text_uthmani":"uthmani_text","text_imlaei":"imlaei_text",' +
    '"page_number":3,"juz_number":3,' +
    '"words":[' +
    '{"id":1,"position":1,"audio_url":"wbw/002_255_001.mp3","char_type_name":"word",' +
    '"text_uthmani":"word_1","page_number":3,"line_number":1,"text":"word_1",' +
    '"translation":{"text":"Allah","language_name":"english"},' +
    '"transliteration":{"text":"allahu","language_name":"english"}},' +
    '{"id":2,"position":2,"char_type_name":"end","text_uthmani":"end_mark",' +
    '"page_number":3,"line_number":1}' +
    '],' +
    '"translations":[' +
    '{"id":96391,"resource_id":20,"text":"Translation of id 20"},' +
    '{"id":96392,"resource_id":131,"text":"Translation of id 131"}' +
    '],' +
    '"audio":{"url":"Alafasy/mp3/002255.mp3","segments":[[0,1,60,610],[1,2,620,1310]]}' +
    '}';

  FixtureJuz =
    '{"id":2,"juz_number":2,"verse_mapping":{"2":"142-252"},"first_verse_id":149,' +
    '"last_verse_id":259,"verses_count":111}';

  FixtureMushaf =
    '{"id":4,"name":"Uthmani Hafs","pages_count":604,"lines_per_page":15,' +
    '"mushaf_type":"madani","font":"me_quran","qirat":{"id":1,"name":"Hafs"}}';

  FixtureMushafIndopak =
    '{"id":7,"name":"Indopak 16 lines","pages_count":548,"lines_per_page":16,' +
    '"mushaf_type":"indopak","font":"indopak-nastaleeq","qirat":{"id":1,"name":"Hafs"}}';

  FixtureSearch =
    '{"search":{"query":"allah","total_results":2862,"current_page":1,"total_pages":287,' +
    '"results":[' +
    '{"verse_key":"5:7","verse_id":676,"text":"verse text","highlighted":null,' +
    '"words":[{"char_type":"word","text":"word_1"},' +
    '{"char_type":"word","text":"allah_word","highlight":true}]}' +
    ']}}';

  FixtureTafsir =
    '{"tafsir":{"verses":{"2:255":{"id":262}},"resource_id":169,' +
    '"resource_name":"Ibn Kathir (Abridged)","language_id":38,' +
    '"slug":"en-tafisr-ibn-kathir",' +
    '"translated_name":{"name":"Ibn Kathir (Abridged)","language_name":"english"},' +
    '"text":"<h2>The Virtue of Ayat Al-Kursi</h2><p>Text.</p>"}}';

  FixtureFullTranslations =
    '{"translations":[' +
    '{"resource_id":20,"text":"First verse"},' +
    '{"resource_id":20,"text":"Second verse"},' +
    '{"resource_id":20,"text":"Third verse"}' +
    '],"meta":{"translation_name":null,"author_name":null,"filters":{}}}';

procedure TTestQuranComAPIModels.JSONHelpers;
var
  Data: TJSONData;
begin
  Data := GetJSON('{"a":{"b":{"s":"text","n":42,"f":true},"nul":null},"arr":[1,2]}');
  try
    AssertEquals('nested string', 'text', QJStrPath(Data, 'a.b.s'));
    AssertEquals('missing string default', 'x', QJStrPath(Data, 'a.b.missing', 'x'));
    AssertEquals('null path default', '', QJStrPath(Data, 'a.nul', ''));
    AssertEquals('int', 42, QJInt(QJPath(Data, 'a.b'), 'n'));
    AssertEquals('int default', 7, QJInt(QJPath(Data, 'a.b'), 'missing', 7));
    AssertTrue('bool', QJBool(QJPath(Data, 'a.b'), 'f'));
    AssertFalse('bool default', QJBool(QJPath(Data, 'a.b'), 'missing'));
    AssertTrue('array found', QJArray(QJPath(Data, 'arr')) <> nil);
    AssertTrue('array index', QJPath(Data, 'arr.1') <> nil);
    AssertTrue('bad index nil', QJPath(Data, 'arr.9') = nil);
    AssertTrue('bad cast nil', QJArray(QJPath(Data, 'a')) = nil);
  finally
    Data.Free;
  end;
end;

procedure TTestQuranComAPIModels.EncodeQueryValue;
begin
  AssertEquals('unreserved kept', 'aZ4-_.~', QJEncodeQueryValue('aZ4-_.~'));
  AssertEquals('space encoded', '%20', QJEncodeQueryValue(' '));
  AssertEquals('colon encoded', '%3A', QJEncodeQueryValue(':'));
  AssertEquals('utf-8 encoded', '%D0%BC', QJEncodeQueryValue(#$D0#$BC)); // 'м'
end;

procedure TTestQuranComAPIModels.BuildQuery;
begin
  AssertEquals('pairs', 'a=1&b=%D1%80', QJBuildQuery(['a=1', 'b=' + #$D1#$80, 'c=', 'd']));
  AssertEquals('empty values skipped', 'a=1', QJBuildQuery(['a=1', 'b=']));
  AssertEquals('no pairs', '', QJBuildQuery([]));
end;

procedure TTestQuranComAPIModels.VerseCountsTable;
var
  I, Sum: Integer;
begin
  Sum := 0;
  for I := Low(QURAN_VERSE_COUNTS) to High(QURAN_VERSE_COUNTS) do
    Sum := Sum + QURAN_VERSE_COUNTS[I];
  AssertEquals('sum of chapter verse counts', QURAN_VERSE_COUNT, Sum);
  AssertEquals('first chapter', 7, QURAN_VERSE_COUNTS[1]);
  AssertEquals('last chapter', 6, QURAN_VERSE_COUNTS[QURAN_CHAPTER_COUNT]);
end;

procedure TTestQuranComAPIModels.FailOnBadVerseKey;
begin
  QuranParseVerseKey('999:1', FOutChapter, FOutVerse);
end;

procedure TTestQuranComAPIModels.VerseKeyHelpers;
var
  C, V: Integer;
begin
  QuranParseVerseKey('2:255', C, V);
  AssertEquals('chapter', 2, C);
  AssertEquals('verse', 255, V);
  AssertEquals('format', '114:6', QuranVerseKey(QURAN_CHAPTER_COUNT, 6));
  AssertEquals('global first', '1:1', QuranGlobalIndexToVerseKey(1));
  AssertEquals('global last', '114:6', QuranGlobalIndexToVerseKey(QURAN_VERSE_COUNT));
  AssertEquals('global into chapter 2', '2:1', QuranGlobalIndexToVerseKey(8));
  AssertEquals('key to global', 262, QuranVerseKeyToGlobalIndex('2:255'));
  AssertEquals('global roundtrip', 6236, QuranVerseKeyToGlobalIndex('114:6'));
  AssertException('bad key raises', EQuranError, @FailOnBadVerseKey);
end;

procedure TTestQuranComAPIModels.StripTajweed;
begin
  AssertEquals('tajweed markup removed',
    'text',
    QuranStripTajweed('<tajweed class=ham_wasl>t</tajweed>e<tajweed class=madda_normal>x</tajweed>t'));
  AssertEquals('plain text kept', 'plain', QuranStripTajweed('plain'));
end;

procedure TTestQuranComAPIModels.StripHTML;
begin
  AssertEquals('footnote sups removed',
    'Allah, the Entirely Merciful.',
    QuranStripHTML('Allah,<sup foot_note=195932>1</sup> the Entirely Merciful.<sup foot_note=1>2</sup>'));
  AssertEquals('other tags keep content',
    'bold text',
    QuranStripHTML('<b>bold</b> text'));
end;

procedure TTestQuranComAPIModels.JoinAudioURL;
begin
  AssertEquals('relative resolved',
    'https://verses.quran.com/Alafasy/mp3/002255.mp3',
    QuranJoinAudioURL('Alafasy/mp3/002255.mp3'));
  AssertEquals('absolute kept',
    'https://example.com/a.mp3',
    QuranJoinAudioURL('https://example.com/a.mp3'));
  AssertEquals('empty stays empty', '', QuranJoinAudioURL(''));
end;

procedure TTestQuranComAPIModels.ChapterMapping;
var
  Data: TJSONData;
  List: TQuranChapterList;
begin
  Data := GetJSON(FixtureChapters);
  try
    List := QuranParseChapters(Data);
    try
      AssertEquals('count', 2, List.Count);
      AssertEquals('id', 1, List[0].ID);
      AssertEquals('revelation place', 'makkah', List[0].RevelationPlace);
      AssertEquals('revelation order', 5, List[0].RevelationOrder);
      AssertFalse('bismillah_pre', List[0].BismillahPre);
      AssertEquals('name simple', 'Al-Fatihah', List[0].NameSimple);
      AssertEquals('verses count', 7, List[0].VersesCount);
      AssertEquals('first page', 1, List[0].FirstPage);
      AssertEquals('last page', 1, List[0].LastPage);
      AssertEquals('translated name', 'Otkrivayushchaya Koran', List[0].TranslatedName.Name);
      AssertTrue('second bismillah_pre', List[1].BismillahPre);
      AssertEquals('second pages', 2, List[1].FirstPage);
      AssertEquals('second last page', 49, List[1].LastPage);
    finally
      List.Free;
    end;
  finally
    Data.Free;
  end;
end;

procedure TTestQuranComAPIModels.PaginationMapping;
var
  Data: TJSONData;
  P: TQuranPagination;
begin
  P := TQuranPagination.Create;
  Data := GetJSON(FixturePagination);
  try
    QuranParsePagination(Data, P);
    AssertEquals('per page', 50, P.PerPage);
    AssertEquals('current page', 2, P.CurrentPage);
    AssertEquals('next page', 3, P.NextPage);
    AssertEquals('total pages', 6, P.TotalPages);
    AssertEquals('total records', 286, P.TotalRecords);
    AssertTrue('has next', P.HasNextPage);
    P.NextPage := 0;
    AssertFalse('no next', P.HasNextPage);
  finally
    Data.Free;
    P.Free;
  end;
end;

procedure TTestQuranComAPIModels.VerseMapping;
var
  Data: TJSONData;
  V: TQuranVerse;
begin
  Data := GetJSON(FixtureVerse);
  try
    V := QuranParseVerse(Data);
  try
    AssertEquals('id', 262, V.ID);
    AssertEquals('verse number', 255, V.VerseNumber);
    AssertEquals('verse key', '2:255', V.VerseKey);
    AssertEquals('chapter from key', 2, V.ChapterID);
    AssertEquals('juz', 3, V.JuzNumber);
    AssertEquals('hizb', 5, V.HizbNumber);
    AssertEquals('rub el hizb', 17, V.RubElHizbNumber);
    AssertEquals('ruku', 35, V.RukuNumber);
    AssertEquals('manzil', 1, V.ManzilNumber);
    AssertEquals('sajdah null is zero', 0, V.SajdahNumber);
    AssertEquals('page', 3, V.PageNumber);
    AssertEquals('uthmani', 'uthmani_text', V.Text(qsUthmani));
    AssertEquals('imlaei', 'imlaei_text', V.Text(qsImlaei));
    AssertEquals('missing script empty', '', V.Text(qsImlaeiSimple));
    AssertEquals('translation 20', 'Translation of id 20', V.TranslationText(20));
    AssertEquals('translation 131', 'Translation of id 131', V.TranslationText(131));
    AssertEquals('missing translation', '', V.TranslationText(999));
    AssertEquals('word count', 2, V.Words.Count);
    AssertEquals('word type', 'word', V.Words[0].CharTypeName);
    AssertEquals('word uthmani', 'word_1', V.Words[0].UthmaniText);
    AssertEquals('word translation', 'Allah', V.Words[0].Translation.Text);
    AssertEquals('word transliteration', 'allahu', V.Words[0].Transliteration.Text);
    AssertEquals('word audio resolved',
      'https://verses.quran.com/wbw/002_255_001.mp3', V.Words[0].AudioAbsoluteURL);
    AssertEquals('end marker type', 'end', V.Words[1].CharTypeName);
    AssertTrue('no word translation', V.Words[1].Translation = nil);
    AssertEquals('audio url', 'Alafasy/mp3/002255.mp3', V.Audio.URL);
    AssertEquals('audio absolute',
      'https://verses.quran.com/Alafasy/mp3/002255.mp3', V.Audio.AudioAbsoluteURL);
    AssertEquals('segment count', 2, V.Audio.SegmentCount);
    AssertEquals('segment start', 60, V.Audio.SegmentStartMS(0));
    AssertEquals('segment end', 1310, V.Audio.SegmentEndMS(1));
    finally
      V.Free;
    end;
  finally
    Data.Free;
  end;
end;

procedure TTestQuranComAPIModels.JuzMapping;
var
  Data: TJSONData;
  J: TQuranJuz;
begin
  Data := GetJSON(FixtureJuz);
  try
    J := QuranParseJuz(Data);
    try
      AssertEquals('juz number', 2, J.JuzNumber);
      AssertEquals('verses count', 111, J.VersesCount);
      AssertEquals('verse range of chapter 2', '142-252', J.VerseRange(2));
      AssertEquals('missing chapter empty', '', J.VerseRange(3));
    finally
      J.Free;
    end;
  finally
    Data.Free;
  end;
end;

procedure TTestQuranComAPIModels.MushafMapping;
var
  Data: TJSONData;
  M1, M2: TQuranMushaf;
begin
  Data := GetJSON(FixtureMushaf);
  try
    M1 := QuranParseMushaf(Data);
    try
      AssertEquals('name', 'Uthmani Hafs', M1.Name);
      AssertEquals('pages', 604, M1.PagesCount);
      AssertEquals('lines', 15, M1.LinesPerPage);
      AssertTrue('madani', M1.MushafType = mtMadani);
      AssertEquals('font', 'me_quran', M1.Font);
      AssertEquals('qirat id', 1, M1.QiratID);
      AssertEquals('qirat name', 'Hafs', M1.QiratName);
    finally
      M1.Free;
    end;
  finally
    Data.Free;
  end;
  Data := GetJSON(FixtureMushafIndopak);
  try
    M2 := QuranParseMushaf(Data);
    try
      AssertTrue('indopak', M2.MushafType = mtIndopak);
    finally
      M2.Free;
    end;
  finally
    Data.Free;
  end;
end;

procedure TTestQuranComAPIModels.SearchMapping;
var
  Data: TJSONData;
  R: TQuranSearchResult;
begin
  Data := GetJSON(FixtureSearch);
  try
    R := QuranParseSearchResult(Data);
    try
      AssertEquals('query', 'allah', R.Query);
      AssertEquals('total results', 2862, R.TotalResults);
      AssertEquals('current page', 1, R.CurrentPage);
      AssertEquals('total pages', 287, R.TotalPages);
      AssertEquals('hits', 1, R.Hits.Count);
      AssertEquals('hit verse key', '5:7', R.Hits[0].VerseKey);
      AssertEquals('hit verse id', 676, R.Hits[0].VerseID);
      AssertFalse('hit not highlighted', R.Hits[0].Highlight);
      AssertEquals('hit words', 2, R.Hits[0].Words.Count);
      AssertFalse('first word not highlighted', R.Hits[0].Words[0].Highlight);
      AssertTrue('second word highlighted', R.Hits[0].Words[1].Highlight);
    finally
      R.Free;
    end;
  finally
    Data.Free;
  end;
end;

procedure TTestQuranComAPIModels.TafsirMapping;
var
  Data: TJSONData;
  T: TQuranTafsirContent;
begin
  Data := GetJSON(FixtureTafsir);
  try
    T := QuranParseTafsirContent(Data);
    try
      AssertEquals('resource id', 169, T.ResourceID);
      AssertEquals('resource name', 'Ibn Kathir (Abridged)', T.ResourceName);
      AssertEquals('language id', 38, T.LanguageID);
      AssertEquals('slug', 'en-tafisr-ibn-kathir', T.Slug);
      AssertEquals('name', 'Ibn Kathir (Abridged)', T.Name);
      AssertTrue('text', Pos('<h2>', T.Text) = 1);
    finally
      T.Free;
    end;
  finally
    Data.Free;
  end;
end;

procedure TTestQuranComAPIModels.FullTranslationKeys;
var
  Data: TJSONData;
  List: TQuranFullTranslationList;
begin
  Data := GetJSON(FixtureFullTranslations);
  try
    List := QuranParseFullTranslations(Data);
    try
      AssertEquals('count', 3, List.Count);
      AssertEquals('first key', '1:1', List[0].VerseKey);
      AssertEquals('second key', '1:2', List[1].VerseKey);
      AssertEquals('third key', '1:3', List[2].VerseKey);
      AssertEquals('resource id', 20, List[0].ResourceID);
    finally
      List.Free;
    end;
  finally
    Data.Free;
  end;
end;

initialization

  RegisterTest(TTestQuranComAPIModels);
end.
