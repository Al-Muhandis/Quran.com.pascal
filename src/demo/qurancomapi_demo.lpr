program qurancomapi_demo;

{
  Console demo of the qurancomapi library (Quran.com API v4).

  Needs internet access and OpenSSL on the host: on Windows put
  libssl-1_1-x64.dll + libcrypto-1_1-x64.dll (or ssleay32.dll + libeay32.dll)
  next to the executable; on Linux install the openssl runtime.
}

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  { Full widestring manager: without it the FPC stub turns every char above
    Latin-1 into "?" during the UTF8Decode round-trip inside fcl-json. }
  cwstring,
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF}
  Classes, SysUtils,
  qurancomapi.client, qurancomapi.types;

var
  Client: TQuranClient;
  Chapters: TQuranChapterList;
  ChapterVerses: TQuranVerseList;
  Mushafs: TQuranMushafList;
  Tafsir: TQuranTafsirContent;
  Translation: string;
  I: Integer;
begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(65001); // UTF-8 console output
  {$ENDIF}

  Client := TQuranClient.Create;
  try
    Client.DefaultLanguage := 'ru';

    // 1. Surah list
    Chapters := Client.Chapters;
    try
      WriteLn(Format('Surahs: %d', [Chapters.Count]));
      for I := 0 to 2 do
        WriteLn(Format('  %d. %s (%s) - %d ayat, mushaf pages %d-%d',
          [Chapters[I].ID, Chapters[I].NameSimple,
           Chapters[I].TranslatedName.Name, Chapters[I].VersesCount,
           Chapters[I].FirstPage, Chapters[I].LastPage]));
    finally
      Chapters.Free;
    end;
    WriteLn;

    // 2. Arabic text in different scripts
    WriteLn('2:255 (Uthmani):');
    WriteLn('  ' + Client.VerseText('2:255'));
    WriteLn('2:255 (Imlaei):');
    WriteLn('  ' + Client.VerseText('2:255', qsImlaei));
    WriteLn;

    // 3. Russian translation (45 = Elmir Kuliev), footnotes stripped
    Translation := QuranStripHTML(Client.VerseTranslationText('2:255', 45));
    WriteLn('2:255 (Kuliev):');
    WriteLn('  ' + Translation);
    WriteLn;

    // 4. Tafsir of one ayah (169 = Ibn Kathir, abridged)
    Tafsir := Client.Tafsir('2:255', 169);
    try
      WriteLn('Tafsir: ', Tafsir.ResourceName);
      WriteLn('  ', Copy(QuranStripHTML(Tafsir.Text), 1, 200), '...');
    finally
      Tafsir.Free;
    end;
    WriteLn;

    // 5. Audio of the ayah (7 = Mishary Alafasy)
    WriteLn('Audio: ', Client.AyahAudioURL('2:255', 7));
    WriteLn;

    // 6. Whole surah with automatic pagination
    ChapterVerses := Client.Verses(1, QuranVersesRequestDefault);
    try
      WriteLn(Format('Al-Fatihah, %d ayat fetched:', [ChapterVerses.Count]));
      for I := 0 to ChapterVerses.Count - 1 do
        WriteLn(Format('  %s %s', [ChapterVerses[I].VerseKey,
          Copy(ChapterVerses[I].UthmaniText, 1, 60)]));
    finally
      ChapterVerses.Free;
    end;
    WriteLn;

    // 7. Mushaf layouts
    Mushafs := Client.Mushafs;
    try
      WriteLn(Format('Mushafs: %d', [Mushafs.Count]));
      for I := 0 to Mushafs.Count - 1 do
        WriteLn(Format('  #%d %s (%d pages, %d lines/page)',
          [Mushafs[I].ID, Mushafs[I].Name, Mushafs[I].PagesCount,
           Mushafs[I].LinesPerPage]));
    finally
      Mushafs.Free;
    end;
  finally
    Client.Free;
  end;
end.
