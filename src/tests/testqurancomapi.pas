unit testqurancomapi;

{
  Integration tests of TQuranClient against the live Quran.com API v4.
  They need internet access and OpenSSL on the host (libssl-1_1-x64.dll /
  libcrypto-1_1-x64.dll or ssleay32.dll / libeay32.dll on Windows). Without
  a loadable OpenSSL runtime the live tests are ignored, so the suite stays
  green on hosts that can only run the offline models tests.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, openssl,
  qurancomapi.client, qurancomapi.types;

type

  { TTestQuranComAPI }

  TTestQuranComAPI = class(TTestCase)
  private
    FClient: TQuranClient;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure Chapters;
    procedure ChapterSingle;
    procedure ChapterInfo;
    procedure VerseByKey;
    procedure VerseTextConvenience;
    procedure VerseTranslationText;
    procedure VerseWords;
    procedure VersesByChapterAutoPagination;
    procedure VersesByPage;
    procedure TafsirByAyah;
    procedure Search;
    procedure AyahAudioURL;
    procedure ChapterAudio;
    procedure Mushafs;
    procedure Juzs;
    procedure FullQuranImlaei;
    procedure FullTranslationKuliev;
    procedure RandomVerse;
  end;

implementation

procedure TTestQuranComAPI.SetUp;
begin
  FClient := nil;
  if not InitSSLInterface then
    Ignore('OpenSSL runtime is not available; skipping live API tests');
  FClient := TQuranClient.Create;
  FClient.DefaultLanguage := 'ru';
end;

procedure TTestQuranComAPI.TearDown;
begin
  FreeAndNil(FClient);
end;

procedure TTestQuranComAPI.Chapters;
var
  List: TQuranChapterList;
begin
  List := FClient.Chapters;
  try
    AssertEquals('chapter count', QURAN_CHAPTER_COUNT, List.Count);
    AssertEquals('first surah', 'Al-Fatihah', List[0].NameSimple);
    AssertEquals('baqarah verses', 286, List[1].VersesCount);
    AssertTrue('russian name translated', List[1].TranslatedName.Name <> '');
    AssertEquals('pages of chapter 2', 2, List[1].FirstPage);
    AssertEquals('last page of chapter 2', 49, List[1].LastPage);
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.ChapterSingle;
var
  Ch: TQuranChapter;
begin
  Ch := FClient.Chapter(2);
  try
    AssertEquals('id', 2, Ch.ID);
    AssertEquals('name', 'Al-Baqarah', Ch.NameSimple);
    AssertEquals('verses', 286, Ch.VersesCount);
    AssertTrue('bismillah_pre', Ch.BismillahPre);
  finally
    Ch.Free;
  end;
end;

procedure TTestQuranComAPI.ChapterInfo;
var
  Info: TQuranChapterInfo;
begin
  Info := FClient.ChapterInfo(2);
  try
    AssertEquals('chapter id', 2, Info.ChapterID);
    AssertTrue('short text', Info.ShortText <> '');
    AssertTrue('text', Length(Info.Text) > 100);
  finally
    Info.Free;
  end;
end;

procedure TTestQuranComAPI.VerseByKey;
var
  Req: TQuranVersesRequest;
  V: TQuranVerse;
begin
  Req := QuranVersesRequestDefault;
  Req.VerseFields := 'text_uthmani,text_imlaei';
  V := FClient.Verse('2:255', Req);
  try
    AssertEquals('key', '2:255', V.VerseKey);
    AssertEquals('number', 255, V.VerseNumber);
    AssertTrue('uthmani text', Length(V.UthmaniText) > 200);
    AssertTrue('imlaei text', Length(V.ImlaeiText) > 200);
  finally
    V.Free;
  end;
end;

procedure TTestQuranComAPI.VerseTextConvenience;
var
  S: string;
begin
  S := FClient.VerseText('1:1');
  AssertTrue('bismillah returned', Pos('بِسْمِ', S) = 1);
end;

procedure TTestQuranComAPI.VerseTranslationText;
var
  S: string;
begin
  // 45 = Elmir Kuliev (russian)
  S := FClient.VerseTranslationText('2:255', 45);
  AssertTrue('kuliev translation', Pos('Аллах', S) > 0);
end;

procedure TTestQuranComAPI.VerseWords;
var
  Req: TQuranVersesRequest;
  V: TQuranVerse;
begin
  Req := QuranVersesRequestDefault;
  Req.Words := True;
  Req.WordFields := 'text_uthmani,translation';
  Req.WordTranslationIDs := '131';
  V := FClient.Verse('1:1', Req);
  try
    // 4 words + the "end" marker
    AssertEquals('word count', 5, V.Words.Count);
    AssertEquals('first word type', 'word', V.Words[0].CharTypeName);
    AssertEquals('last word type', 'end', V.Words[4].CharTypeName);
    AssertTrue('word translation', V.Words[0].Translation.Text <> '');
    AssertTrue('word audio url', V.Words[0].AudioAbsoluteURL <> '');
  finally
    V.Free;
  end;
end;

procedure TTestQuranComAPI.VersesByChapterAutoPagination;
var
  Req: TQuranVersesRequest;
  List: TQuranVerseList;
begin
  Req := QuranVersesRequestDefault;
  List := FClient.Verses(2, Req); // 286 verses over several pages
  try
    AssertEquals('all verses fetched', 286, List.Count);
    AssertEquals('first key', '2:1', List[0].VerseKey);
    AssertEquals('last key', '2:286', List[285].VerseKey);
    AssertEquals('pagination of last request', 6, FClient.LastPagination.TotalPages);
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.VersesByPage;
var
  Req: TQuranVersesRequest;
  List: TQuranVerseList;
begin
  Req := QuranVersesRequestDefault;
  List := FClient.VersesByPage(2, Req);
  try
    AssertTrue('page 2 has verses', List.Count > 0);
    AssertEquals('first verse of page 2', '2:1', List[0].VerseKey);
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.TafsirByAyah;
var
  T: TQuranTafsirContent;
begin
  T := FClient.Tafsir('2:255', 169); // Ibn Kathir (Abridged)
  try
    AssertEquals('resource', 169, T.ResourceID);
    AssertTrue('text is html', Pos('<', T.Text) > 0);
    AssertTrue('text size', Length(T.Text) > 200);
  finally
    T.Free;
  end;
end;

procedure TTestQuranComAPI.Search;
var
  R: TQuranSearchResult;
begin
  R := FClient.Search('الله', 'en', 0, 1);
  try
    AssertTrue('results found', R.TotalResults >= 1);
    AssertEquals('page size', 1, R.Hits.Count);
    AssertTrue('hit key', R.Hits[0].VerseKey <> '');
  finally
    R.Free;
  end;
end;

procedure TTestQuranComAPI.AyahAudioURL;
var
  URL: string;
begin
  URL := FClient.AyahAudioURL('2:255', 7); // Mishary Alafasy
  AssertTrue('absolute url', Pos('https://', URL) = 1);
  AssertTrue('alafasy path', Pos('002255.mp3', URL) > 0);
end;

procedure TTestQuranComAPI.ChapterAudio;
var
  List: TQuranAudioFileList;
begin
  List := FClient.ChapterAudio(1, 7);
  try
    AssertEquals('audio files of chapter 1', 7, List.Count);
    AssertEquals('first verse key', '1:1', List[0].VerseKey);
    AssertTrue('first url', Pos('001001.mp3', List[0].URL) > 0);
    AssertTrue('absolute', Pos('https://', List[0].AudioAbsoluteURL) = 1);
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.Mushafs;
var
  List: TQuranMushafList;
  I: Integer;
  Found: Boolean;
begin
  List := FClient.Mushafs;
  try
    AssertTrue('mushafs listed', List.Count >= 10);
    Found := False;
    for I := 0 to List.Count - 1 do
      if List[I].ID = 4 then
      begin
        Found := True;
        AssertEquals('uthmani hafs name', 'Uthmani Hafs', List[I].Name);
        AssertEquals('uthmani hafs pages', 604, List[I].PagesCount);
        AssertTrue('uthmani hafs madani', List[I].MushafType = mtMadani);
      end;
    AssertTrue('uthmani hafs found', Found);
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.Juzs;
var
  List: TQuranJuzList;
  I: Integer;
  Last: TQuranJuz;
begin
  List := FClient.Juzs;
  try
    AssertTrue('juzs listed', List.Count >= 30);
    Last := nil;
    for I := 0 to List.Count - 1 do
      if (Last = nil) or (List[I].JuzNumber > Last.JuzNumber) then
        Last := List[I];
    AssertEquals('juz 30 exists', 30, Last.JuzNumber);
    AssertTrue('juz 30 mapping', Last.VerseRange(78) <> '');
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.FullQuranImlaei;
var
  List: TQuranVerseList;
begin
  List := FClient.FullQuran(qsImlaei);
  try
    AssertEquals('all verses', QURAN_VERSE_COUNT, List.Count);
    AssertEquals('first key', '1:1', List[0].VerseKey);
    AssertEquals('last key', '114:6', List[List.Count - 1].VerseKey);
    AssertTrue('first text is bismillah', Pos('بِسْمِ', List[0].ImlaeiText) = 1);
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.FullTranslationKuliev;
var
  List: TQuranFullTranslationList;
begin
  List := FClient.FullTranslation(45); // Elmir Kuliev (russian)
  try
    AssertEquals('all verses', QURAN_VERSE_COUNT, List.Count);
    AssertEquals('first key', '1:1', List[0].VerseKey);
    AssertTrue('first text', List[0].Text <> '');
    // global index 262 = 2:255
    AssertEquals('key of ayat al-kursi', '2:255', List[261].VerseKey);
    AssertTrue('ayat al-kursi text', Pos('Аллах', List[261].Text) > 0);
  finally
    List.Free;
  end;
end;

procedure TTestQuranComAPI.RandomVerse;
var
  Req: TQuranVersesRequest;
  V: TQuranVerse;
begin
  Req := QuranVersesRequestDefault;
  V := FClient.RandomVerse(Req);
  try
    AssertTrue('random verse key', V.VerseKey <> '');
    AssertTrue('random verse text', V.UthmaniText <> '');
  finally
    V.Free;
  end;
end;

initialization

  RegisterTest(TTestQuranComAPI);
end.
