# Quran.com.pascal

Quran.com API client for Free Pascal / Lazarus.

A typed client for the [Quran.com API v4](https://quran.api-docs.io/v4/getting-started/introduction)
(`https://api.quran.com/api/v4`) — chapters, verses in every script variant,
translations, tafsirs, recitation audio, search, juzs, mushafs and full-Quran
text dumps. Built for sites, server backends and bots that need a verified
source of Quran text (falaq.ru, koran.kz, namaz_rus, …).

MIT licensed, no dependencies beyond the FPC RTL/FCL (`fphttpclient`,
`fpjson`, OpenSSL runtime).

## Units

| Unit | Contents |
| --- | --- |
| `qurancomapi.client` | `TQuranClient` (all API calls), `EQuranAPIError`, `TQuranVersesRequest` |
| `qurancomapi.types` | models (`TQuranChapter`, `TQuranVerse`, …), `QuranParse*` mapping, verse key math, `QuranStripTajweed` / `QuranStripHTML` |
| `qurancomapi.json` | null-safe JSON helpers (`QJStr`, `QJPath`, …), query building |

## Installation

* **Lazarus package** (recommended): `Package → Open package file…` →
  `src/qurancomapi.lpk`, then add the `qurancomapi` package to your project
  requirements.
* **Plain search path**: add the `src` directory to your project's unit
  search path and put the units you need into `uses`.

Quick start:

```pascal
uses qurancomapi.client, qurancomapi.types;

var
  Client: TQuranClient;
  Verses: TQuranVerseList;
  I: Integer;
begin
  Client := TQuranClient.Create;
  try
    Client.DefaultLanguage := 'ru';

    WriteLn(Client.VerseText('2:255'));                  // Uthmani text
    WriteLn(Client.VerseText('2:255', qsImlaei));        // Imlaei script
    WriteLn(Client.VerseTranslationText('2:255', 45));   // Kuliev (russian)
    WriteLn(QuranStripHTML(                              // plain text
      Client.VerseTranslationText('2:255', 45)));
    WriteLn(Client.TafsirText('2:255', 169));            // Ibn Kathir (HTML)
    WriteLn(Client.AyahAudioURL('2:255', 7));            // Alafasy mp3

    // Whole surah, automatic pagination:
    Verses := Client.Verses(2, QuranVersesRequestDefault);
    try
      for I := 0 to Verses.Count - 1 do
        WriteLn(Verses[I].VerseKey, ' ', Verses[I].UthmaniText);
    finally
      Verses.Free;
    end;
  finally
    Client.Free;
  end;
end.
```

More in `src/demo/qurancomapi_demo.lpr`.

## API coverage

All endpoints below are exercised by the live integration tests
(`src/tests`):

| Method | Endpoint(s) |
| --- | --- |
| Chapters | `chapters`, `chapters/{id}`, `chapters/{id}/info` |
| Verses | `verses/by_chapter`, `verses/by_page`, `verses/by_juz`, `verses/by_hizb`, `verses/by_rub`, `verses/by_manzil`, `verses/by_ruku`, `verses/by_key`, `verses/random` |
| Verse options | `fields` (scripts), `translations`, `words` + `word_fields` + `word_translations`, `audio` (with timing segments) |
| Full text | `quran/verses/uthmani`, `quran/verses/imlaei`, `quran/verses/uthmani_tajweed`, `quran/translations/{id}` |
| Tafsirs | `resources/tafsirs`, `tafsirs/{id}/by_ayah/{key}` |
| Audio | `resources/recitations`, `recitations/{id}/by_chapter`, `recitations/{id}/by_juz`, `recitations/{id}/by_page`, `recitations/{id}/by_rub`, `recitations/{id}/by_manzil`, `recitations/{id}/by_ruku`, `recitations/{id}/by_ayah` |
| Search | `search` |
| Structure | `juzs`, `mushafs` |
| Resources | `resources/languages`, `resources/translations`, `resources/verse_media`, `resources/recitation_styles` |

Anything not wrapped is reachable through `Client.RawJSON(path, query)` /
`Client.RawText(path, query)`.

Notes:

* Verse texts exclude Bismillah (as on quran.com); chapters carry
  `BismillahPre` so you can render it where your layout needs it.
* The API does not expose word-level mushaf text; `text_uthmani` is the
  Uthmani Hafs script also used by the madani mushafs.
* Some translation resources return an empty `quran/translations/{id}`
  dump (API quirk, e.g. id 131); use per-verse translations there.

## Strings and encodings

All strings are UTF-8, kept as delivered by the API: the library converts
fpjson's `UTF8String` values without charset conversion, so Arabic and
Cyrillic text survives on every platform (a plain assignment would
mangle it into the ANSI codepage on Windows). Lazarus LCL applications
can assign the values directly; console programs may want
`SetConsoleOutputCP(65001)` on Windows (see the demo). Tafsir texts and
footnoted translations contain HTML — `QuranStripHTML` and
`QuranStripTajweed` give plain text.

## HTTPS / OpenSSL

`TQuranClient` uses `TFPHttpClient`, which needs an OpenSSL runtime for
HTTPS:

* **Windows**: ship `libssl-1_1-x64.dll` + `libcrypto-1_1-x64.dll`
  (OpenSSL 1.1.x, e.g. from the
  [ICS binaries page](https://wiki.overbyte.eu/wiki/index.php/ICS_Download))
  next to the executable — the legacy `ssleay32.dll` + `libeay32.dll`
  pair works too.
* **Linux**: install the OpenSSL runtime of your distribution
  (`libssl` package; FPC 3.2.2 loads OpenSSL 1.1).
* Tune `Client.HttpClient` (proxy, certificates, timeouts) for advanced
  setups. One `TQuranClient` per thread.

## Tests

`src/tests/qurancomapi_tests.lpi` is a console FPCUnit runner (this is
what CI executes):

```
cd src/tests
qurancomapi_tests --all --format=plain
```

`testqurancomapi_models` covers model mapping and helpers offline with
captured API fixtures; `testqurancomapi` runs against the live API and is
ignored automatically when no OpenSSL runtime is loadable. The suite is
heaptrc-clean (zero unfreed blocks with the Debug project settings).

## License

MIT — see [LICENSE](LICENSE).
