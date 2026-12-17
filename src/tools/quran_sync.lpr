program quran_sync;

{
  quran_sync - check an Arabic Quran table against Quran.com and migrate it.

  Reads a table `arab` export (SuraNumber, AyatNumber, QText) written by
  `mysql --batch` as TSV. The reference is the verified Imlaei text of the
  Quran.com API v4 (quran/verses/imlaei), taken as is: like the table, the
  API text keeps the basmala out of the first verse.

    quran_sync --in <export.tsv> [--check] [--report <out.md>]
               [--report-json <out.json>] [--sql <out.sql>]
               [--bismillah inline]

  --check   compare the export with the API verse by verse, character by
            character; prints a summary and, with --report / --report-json,
            writes a report listing every differing verse with its category.
  --sql     write a script replacing the table content by the API text:
            SET NAMES utf8mb4, TRUNCATE, multi-row INSERTs of 100 verses.
  --bismillah inline
            for sites that keep the basmala inside the first verse: the
            reference of x:1 (every surah but 1 and 9) is prefixed with the
            basmala of 1:1. Off by default.

  A differing verse gets the first of these categories that applies:
    letter              letter skeleton differs (another, missing, extra letter)
    hamza/madda         letters differ only in hamza and madda notation
    diacritics          same letters, vowel marks differ
    ligature/combining  superscript alef, waqf signs, mark order, word spacing
    bismillah           differs only by the basmala prefix

  Exit codes: 0 success (differences are no error), 1 file / API / data
  error, 2 command line error.

  Text is handled as raw UTF-8 bytes, without code page conversions. HTTPS
  needs the OpenSSL runtime next to the executable on Windows.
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

type
  { A broken export file, an unexpected API dump, an unwritable output }
  EQuranSyncError = class(Exception);

  { Code points of a string, in order }
  TCodePoints = array of Cardinal;
  TIntArray = array of Integer;
  TWordArray = array of string;

  { Kind of difference between two words }
  TDiffKind = (dkLetter, dkHamza, dkDiacritics, dkCombining);

  { Category of a verse against the reference, by severity }
  TCategory = (catIdentical, catLetter, catHamza, catDiacritics, catCombining,
    catBismillah);

  { Informational flags of a differing verse }
  TTag = (tagBismillah, tagSuperscriptAlef, tagWaqf, tagWhitespace,
    tagMarkOrder);
  TTags = set of TTag;

  { A changed word pair; DbOnly / ApiOnly mark a word without counterpart }
  TChange = record
    DbWord, ApiWord: string;
    DbOnly, ApiOnly: Boolean;
    Kind: TDiffKind;
  end;
  TChanges = array of TChange;

  { Result of comparing one verse }
  TVerseDiff = record
    Key: string;
    { The export has no row for the verse }
    DbMissing: Boolean;
    Category: TCategory;
    Tags: TTags;
    DbText, ApiText: string;
    Changes: TChanges;
  end;
  TVerseDiffs = array of TVerseDiff;

  { A row of the export }
  TDbVerse = record
    Sura, Aya: Integer;
    Text: string;
  end;
  { Indexed by global verse index - 1 (QuranVerseKeyToGlobalIndex); Sura = 0
    marks a verse the export lacks }
  TDbVerses = array of TDbVerse;

  { Comparison views of one word }
  TWordView = record
    Letters, WithDiac: TCodePoints;
  end;
  TWordViews = array of TWordView;

  { Filters of TextView }
  TViewOption = (voMarks, voSuperscript, voCanonical, voSpaces);
  TViewOptions = set of TViewOption;

  { Counts of one check }
  TSummary = record
    Total, Identical, Different, Missing: Integer;
    CategoryCounts: array[catLetter..catBismillah] of Integer;
    TagCounts: array[TTag] of Integer;
  end;

  { What a run works on }
  TRunInfo = record
    InFile: string;
    { Verses and surahs found in the export }
    DbVerses, DbSurahs: Integer;
    { Verses of the API dump }
    ApiVerses: Integer;
    BismillahInline: Boolean;
    { Local time of the run }
    Stamp: string;
  end;

  { Command line }
  TOptions = record
    InFile: string;
    Check: Boolean;
    ReportFile, ReportJsonFile, SqlFile: string;
    BismillahInline: Boolean;
    Help: Boolean;
  end;

const
  EXIT_ERROR = 1;
  EXIT_USAGE = 2;

  { Rows per INSERT statement of the generated SQL }
  SQL_ROWS_PER_INSERT = 100;

  { Alignment cost of replacing a word by kind, and of a word left unpaired }
  KindCost: array[TDiffKind] of Integer = (10, 6, 3, 1);
  GapCost = 10;

  CategoryNames: array[TCategory] of string =
    ('identical', 'letter', 'hamza/madda', 'diacritics',
     'ligature/combining', 'bismillah');
  CategoryDescriptions: array[catLetter..catBismillah] of string = (
    'Letter skeleton differs: another, missing or extra letter.',
    'Letters differ only in the notation of hamza and madda (hamza seat, bare madda, final yeh-hamza forms).',
    'Same letters, vowel marks differ.',
    'Differ only in combining characters and layout: superscript alef, waqf signs, mark order, word spacing.',
    'Differs only by the basmala prefix.');
  TagNames: array[TTag] of string =
    ('bismillah', 'superscript-alef', 'waqf', 'whitespace', 'mark-order');
  TagDescriptions: array[TTag] of string = (
    'The verse text contains the basmala phrase.',
    'The texts differ in the superscript alef (U+0670).',
    'The texts differ in waqf (stop) signs.',
    'The texts are split into a different number of words.',
    'Combining marks follow in a different order.');
  KindNames: array[TDiffKind] of string =
    ('letter', 'hamza/madda', 'diacritics', 'ligature/combining');

  { Code points the classification is built on }
  CP_TAB = $0009;
  CP_LF = $000A;
  CP_CR = $000D;
  CP_SPACE = $0020;
  CP_NBSP = $00A0;
  CP_FIGURE_SPACE = $2007;
  CP_NARROW_NBSP = $202F;
  CP_HAMZA = $0621;              { standalone hamza }
  CP_MADDA = $0622;              { alef with madda }
  CP_YEH_HAMZA = $0626;          { yeh with hamza }
  CP_ALEF = $0627;
  CP_ALEF_MAKSURA = $0649;
  CP_YEH = $064A;
  CP_SUPERSCRIPT_ALEF = $0670;
  CP_ALEF_WASLA = $0671;

  { "Bismi llah", letters only }
  BismillahCP: array[0..6] of Cardinal =
    ($0628, $0633, $0645, $0627, $0644, $0644, $0647);
  { The full basmala, letters only }
  BasmalaCP: array[0..18] of Cardinal =
    ($0628, $0633, $0645, $0627, $0644, $0644, $0647,
     $0627, $0644, $0631, $062D, $0645, $0646,
     $0627, $0644, $0631, $062D, $064A, $0645);
  { Letters of the four basmala words, and where each word starts }
  BasmalaWordLens: array[0..3] of Integer = (3, 4, 6, 6);
  BasmalaWordOffsets: array[0..3] of Integer = (0, 3, 7, 13);

var
  { Right arrow (U+2192) as UTF-8 for the change lists of the reports }
  Arrow: string;

{ ---------------------------------------------------------------- basics }

procedure Fail(const AMessage: string);
begin
  raise EQuranSyncError.Create(AMessage);
end;

{ UTF-8 bytes of the given code points }
function UTF8Of(const ACodes: array of Cardinal): string;
var
  I: Integer;
  CP: Cardinal;
begin
  Result := '';
  for I := 0 to High(ACodes) do
  begin
    CP := ACodes[I];
    if CP < $80 then
      Result := Result + Chr(Byte(CP))
    else if CP < $800 then
      Result := Result + Chr(Byte($C0 or (CP shr 6))) +
        Chr(Byte($80 or (CP and $3F)))
    else if CP < $10000 then
      Result := Result + Chr(Byte($E0 or (CP shr 12))) +
        Chr(Byte($80 or ((CP shr 6) and $3F))) +
        Chr(Byte($80 or (CP and $3F)))
    else
      Result := Result + Chr(Byte($F0 or (CP shr 18))) +
        Chr(Byte($80 or ((CP shr 12) and $3F))) +
        Chr(Byte($80 or ((CP shr 6) and $3F))) +
        Chr(Byte($80 or (CP and $3F)));
  end;
end;

{ Splits AText into code points; invalid bytes stand for themselves.
  APositions gets the 1-based offset of every code point plus a closing
  Length(AText) + 1. }
procedure DecodeUTF8(const AText: string; out ACodes: TCodePoints;
  out APositions: TIntArray);
var
  I, K, Len, N: Integer;
  CP: Cardinal;
  B: Byte;
  Valid: Boolean;
begin
  SetLength(ACodes, Length(AText));
  SetLength(APositions, Length(AText) + 1);
  N := 0;
  I := 1;
  while I <= Length(AText) do
  begin
    B := Byte(AText[I]);
    Valid := True;
    if B < $80 then
    begin
      CP := B;
      Len := 1;
    end
    else if (B and $E0) = $C0 then
    begin
      CP := B and $1F;
      Len := 2;
    end
    else if (B and $F0) = $E0 then
    begin
      CP := B and $0F;
      Len := 3;
    end
    else if (B and $F8) = $F0 then
    begin
      CP := B and $07;
      Len := 4;
    end
    else
    begin
      CP := B;
      Len := 1;
      Valid := False;
    end;
    if Valid and (I + Len - 1 > Length(AText)) then
      Valid := False;
    if Valid then
      for K := 1 to Len - 1 do
        if (Byte(AText[I + K]) and $C0) <> $80 then
        begin
          Valid := False;
          Break;
        end
        else
          CP := (CP shl 6) or (Byte(AText[I + K]) and $3F);
    if not Valid then
    begin
      CP := B;
      Len := 1;
    end;
    ACodes[N] := CP;
    APositions[N] := I;
    Inc(N);
    Inc(I, Len);
  end;
  APositions[N] := Length(AText) + 1;
  SetLength(ACodes, N);
  SetLength(APositions, N + 1);
end;

{ ------------------------------------------------------ character classes }

function IsWideSpace(const ACP: Cardinal): Boolean;
begin
  Result := (ACP = CP_TAB) or (ACP = CP_LF) or (ACP = CP_CR) or
    (ACP = CP_SPACE) or (ACP = CP_NBSP) or (ACP = CP_FIGURE_SPACE) or
    (ACP = CP_NARROW_NBSP);
end;

{ Quranic annotation signs: waqf, sajda and the like }
function IsServiceMark(const ACP: Cardinal): Boolean;
begin
  Result := ((ACP >= $06D6) and (ACP <= $06DC)) or (ACP = $06DD) or
    (ACP = $06DE) or (ACP = $06DF) or (ACP = $06E9);
end;

{ Harakat and every other Arabic combining mark, superscript alef included }
function IsCombiningMark(const ACP: Cardinal): Boolean;
begin
  Result := ((ACP >= $064B) and (ACP <= $065F)) or
    (ACP = CP_SUPERSCRIPT_ALEF);
end;

{ The six letters carrying a hamza: standalone, on alef (with madda, above,
  below), on waw, on yeh }
function IsHamzaCarrier(const ACP: Cardinal): Boolean;
begin
  Result := (ACP >= CP_HAMZA) and (ACP <= CP_YEH_HAMZA);
end;

{ Combining class of a mark, for the canonical order of NFC }
function CombiningClass(const ACP: Cardinal): Byte;
begin
  case ACP of
    $064B..$0650: Result := 30;
    $0651: Result := 33;
    $0652: Result := 34;
    $0653..$0656, $065A: Result := 220;
    $0657..$0659, $065B..$065F: Result := 230;
  else
    Result := 0;
  end;
end;

{ ----------------------------------------------------------- text views }

{ Puts every run of combining marks into canonical order (stable, by
  combining class), the order of NFC, so that a mere order difference does
  not pass for a difference of the marks themselves. }
procedure CanonicalizeMarks(var ACodes: TCodePoints);
var
  I, J, K, RunStart: Integer;
  CP: Cardinal;
begin
  I := 0;
  while I < Length(ACodes) do
    if IsCombiningMark(ACodes[I]) then
    begin
      RunStart := I;
      while (I < Length(ACodes)) and IsCombiningMark(ACodes[I]) do
        Inc(I);
      for J := RunStart + 1 to I - 1 do
      begin
        CP := ACodes[J];
        K := J;
        while (K > RunStart) and
          (CombiningClass(ACodes[K - 1]) > CombiningClass(CP)) do
        begin
          ACodes[K] := ACodes[K - 1];
          Dec(K);
        end;
        ACodes[K] := CP;
      end;
    end
    else
      Inc(I);
end;

{ Code points of AText reduced for comparison. Quranic service marks never
  survive; combining marks only with voMarks (the superscript alef needs
  voSuperscript); blanks are kept as single spaces with voSpaces and dropped
  otherwise. voCanonical orders the marks first. }
function TextView(const AText: string; const AOptions: TViewOptions): TCodePoints;
var
  Codes: TCodePoints;
  Positions: TIntArray;
  I, N: Integer;
  CP: Cardinal;
  PendingSpace: Boolean;
begin
  Result := nil;
  DecodeUTF8(AText, Codes, Positions);
  if voCanonical in AOptions then
    CanonicalizeMarks(Codes);
  SetLength(Result, Length(Codes));
  N := 0;
  PendingSpace := False;
  for I := 0 to High(Codes) do
  begin
    CP := Codes[I];
    if IsWideSpace(CP) then
    begin
      PendingSpace := True;
      Continue;
    end;
    if IsServiceMark(CP) then
      Continue;
    if IsCombiningMark(CP) and
      not (((CP = CP_SUPERSCRIPT_ALEF) and (voSuperscript in AOptions)) or
           ((CP <> CP_SUPERSCRIPT_ALEF) and (voMarks in AOptions))) then
      Continue;
    if PendingSpace and (voSpaces in AOptions) and (N > 0) then
    begin
      Result[N] := CP_SPACE;
      Inc(N);
    end;
    PendingSpace := False;
    Result[N] := CP;
    Inc(N);
  end;
  SetLength(Result, N);
end;

function SameSeq(const AA, AB: TCodePoints): Boolean;
var
  I: Integer;
begin
  Result := Length(AA) = Length(AB);
  if not Result then
    Exit;
  for I := 0 to High(AA) do
    if AA[I] <> AB[I] then
    begin
      Result := False;
      Exit;
    end;
end;

function SeqStartsWith(const ASeq: TCodePoints;
  const APattern: array of Cardinal): Boolean;
var
  K: Integer;
begin
  Result := Length(ASeq) >= Length(APattern);
  if not Result then
    Exit;
  for K := 0 to High(APattern) do
    if ASeq[K] <> APattern[K] then
    begin
      Result := False;
      Exit;
    end;
end;

function ContainsSeq(const ASeq: TCodePoints;
  const APattern: array of Cardinal): Boolean;
var
  I, K: Integer;
begin
  Result := False;
  if Length(APattern) > Length(ASeq) then
    Exit;
  for I := 0 to Length(ASeq) - Length(APattern) do
  begin
    Result := True;
    for K := 0 to High(APattern) do
      if ASeq[I + K] <> APattern[K] then
      begin
        Result := False;
        Break;
      end;
    if Result then
      Exit;
  end;
end;

{ The verse starts with the full basmala and goes on beyond it }
function HasBasmalaPrefix(const ALetters: TCodePoints): Boolean;
begin
  Result := (Length(ALetters) > Length(BasmalaCP)) and
    SeqStartsWith(ALetters, BasmalaCP);
end;

{ Cuts the leading basmala off AText and returns the rest without the blanks
  after it; '' when the text is the basmala alone or does not start with it.
  Diacritics, service marks and the spacing of the basmala itself are free. }
function StripBasmala(const AText: string): string;
var
  Codes: TCodePoints;
  Positions: TIntArray;
  I, WordNo, Letter: Integer;
  SawSpace: Boolean;
begin
  Result := '';
  DecodeUTF8(AText, Codes, Positions);
  WordNo := 0;
  Letter := 0;
  SawSpace := True;
  for I := 0 to High(Codes) do
  begin
    if IsWideSpace(Codes[I]) then
    begin
      SawSpace := True;
      Continue;
    end;
    if IsCombiningMark(Codes[I]) or IsServiceMark(Codes[I]) then
      Continue;
    if WordNo >= 4 then
    begin
      Result := Copy(AText, Positions[I], MaxInt);
      Exit;
    end;
    if (Letter = 0) and not SawSpace then
      Exit;
    if Codes[I] <> BasmalaCP[BasmalaWordOffsets[WordNo] + Letter] then
      Exit;
    SawSpace := False;
    Inc(Letter);
    if Letter = BasmalaWordLens[WordNo] then
    begin
      Inc(WordNo);
      Letter := 0;
    end;
  end;
end;

function CountSuperscriptAlefs(const AText: string): Integer;
var
  Codes: TCodePoints;
  Positions: TIntArray;
  I: Integer;
begin
  DecodeUTF8(AText, Codes, Positions);
  Result := 0;
  for I := 0 to High(Codes) do
    if Codes[I] = CP_SUPERSCRIPT_ALEF then
      Inc(Result);
end;

function CountServiceMarks(const AText: string): Integer;
var
  Codes: TCodePoints;
  Positions: TIntArray;
  I: Integer;
begin
  DecodeUTF8(AText, Codes, Positions);
  Result := 0;
  for I := 0 to High(Codes) do
    if IsServiceMark(Codes[I]) then
      Inc(Result);
end;

{ ------------------------------------------------------------- hamza }

{ True when two letter skeletons (with word separators) differ only in the
  notation of hamza and madda: any hamza carrier matches any other; the
  madda alef also matches a plain alef, two alefs or an alef next to a
  carrier; yeh or alef maksura followed by a standalone hamza matches yeh
  with hamza; an alef closing a word right after a carrier is optional
  (khati-an = khati'-an); word separators are not significant. }
function HamzaEquiv(const AA, AB: TCodePoints): Boolean;
var
  Memo: array of array of Byte;

  function Match(I, J: Integer): Boolean;
  var
    X, Y: Cardinal;
  begin
    if (I = Length(AA)) and (J = Length(AB)) then
    begin
      Result := True;
      Exit;
    end;
    if Memo[I][J] <> 0 then
    begin
      Result := Memo[I][J] = 1;
      Exit;
    end;
    Result := False;
    if (I < Length(AA)) and (AA[I] = CP_ALEF) and (I > 0) and
      IsHamzaCarrier(AA[I - 1]) and
      ((I = High(AA)) or (AA[I + 1] = CP_SPACE)) and Match(I + 1, J) then
      Result := True;
    if not Result and (J < Length(AB)) and (AB[J] = CP_ALEF) and (J > 0) and
      IsHamzaCarrier(AB[J - 1]) and
      ((J = High(AB)) or (AB[J + 1] = CP_SPACE)) and Match(I, J + 1) then
      Result := True;
    if not Result and (I < Length(AA)) and (AA[I] = CP_SPACE) and
      Match(I + 1, J) then
      Result := True;
    if not Result and (J < Length(AB)) and (AB[J] = CP_SPACE) and
      Match(I, J + 1) then
      Result := True;
    if Result then
    begin
      Memo[I][J] := 1;
      Exit;
    end;
    if (I = Length(AA)) or (J = Length(AB)) then
    begin
      Memo[I][J] := 2;
      Exit;
    end;
    X := AA[I];
    Y := AB[J];
    if (X = CP_MADDA) or (Y = CP_MADDA) then
    begin
      if (X = CP_MADDA) and (Y = CP_MADDA) then
        Result := Match(I + 1, J + 1)
      else if X = CP_MADDA then
      begin
        if Y = CP_ALEF then
          Result := Match(I + 1, J + 1) or
            ((J + 1 < Length(AB)) and
             ((AB[J + 1] = CP_ALEF) or IsHamzaCarrier(AB[J + 1])) and
             Match(I + 1, J + 2))
        else
          Result := IsHamzaCarrier(Y) and (J + 1 < Length(AB)) and
            (AB[J + 1] = CP_ALEF) and Match(I + 1, J + 2);
      end
      else
      begin
        if X = CP_ALEF then
          Result := Match(I + 1, J + 1) or
            ((I + 1 < Length(AA)) and
             ((AA[I + 1] = CP_ALEF) or IsHamzaCarrier(AA[I + 1])) and
             Match(I + 2, J + 1))
        else
          Result := IsHamzaCarrier(X) and (I + 1 < Length(AA)) and
            (AA[I + 1] = CP_ALEF) and Match(I + 2, J + 1);
      end;
    end
    else if IsHamzaCarrier(X) and IsHamzaCarrier(Y) then
      Result := Match(I + 1, J + 1)
    else if ((X = CP_YEH) or (X = CP_ALEF_MAKSURA)) and
      (I + 1 < Length(AA)) and (AA[I + 1] = CP_HAMZA) and
      (Y = CP_YEH_HAMZA) then
      Result := Match(I + 2, J + 1)
    else if ((Y = CP_YEH) or (Y = CP_ALEF_MAKSURA)) and
      (J + 1 < Length(AB)) and (AB[J + 1] = CP_HAMZA) and
      (X = CP_YEH_HAMZA) then
      Result := Match(I + 1, J + 2)
    else if ((X = CP_ALEF_WASLA) and (Y = CP_ALEF)) or
      ((Y = CP_ALEF_WASLA) and (X = CP_ALEF)) then
      Result := Match(I + 1, J + 1)
    else if X = Y then
      Result := Match(I + 1, J + 1);
    if Result then
      Memo[I][J] := 1
    else
      Memo[I][J] := 2;
  end;

begin
  SetLength(Memo, Length(AA) + 1, Length(AB) + 1);
  Result := Match(0, 0);
end;

{ --------------------------------------------------------------- words }

{ Blanks separated words. Tokens made of Quranic service marks only are
  dropped: the API text spaces its waqf signs off as separate "words". }
function SplitWords(const AText: string): TWordArray;
var
  Codes: TCodePoints;
  Positions: TIntArray;
  List: TStringList;
  I, K, Start: Integer;
  OnlyService: Boolean;
begin
  Result := nil;
  List := TStringList.Create;
  try
    DecodeUTF8(AText, Codes, Positions);
    Start := -1;
    for I := 0 to Length(Codes) do
    begin
      if (I < Length(Codes)) and not IsWideSpace(Codes[I]) then
      begin
        if Start < 0 then
          Start := I;
        Continue;
      end;
      if Start >= 0 then
      begin
        OnlyService := True;
        for K := Start to I - 1 do
          if not IsServiceMark(Codes[K]) then
          begin
            OnlyService := False;
            Break;
          end;
        if not OnlyService then
          List.Add(Copy(AText, Positions[Start], Positions[I] - Positions[Start]));
        Start := -1;
      end;
    end;
    SetLength(Result, List.Count);
    for I := 0 to List.Count - 1 do
      Result[I] := List[I];
  finally
    List.Free;
  end;
end;

procedure BuildWordViews(const AWords: TWordArray; out AViews: TWordViews);
var
  I: Integer;
begin
  SetLength(AViews, Length(AWords));
  for I := 0 to High(AWords) do
  begin
    AViews[I].Letters := TextView(AWords[I], []);
    AViews[I].WithDiac := TextView(AWords[I], [voMarks, voCanonical]);
  end;
end;

{ Kind of difference between two words }
function WordKind(const AA, AB: TWordView): TDiffKind;
begin
  if not SameSeq(AA.Letters, AB.Letters) then
  begin
    if HamzaEquiv(AA.Letters, AB.Letters) then
      Result := dkHamza
    else
      Result := dkLetter;
  end
  else if not SameSeq(AA.WithDiac, AB.WithDiac) then
    Result := dkDiacritics
  else
    Result := dkCombining;
end;

{ Needleman-Wunsch alignment of the two word lists. A replacement costs by
  its kind, less than the two gaps it would otherwise take, so that a word
  changed in its marks is paired with its counterpart. An index of -1 marks
  a word without counterpart. }
procedure AlignWords(const ADb, AApi: TWordViews; out ADbIndex,
  AApiIndex: TIntArray);
var
  N, M, I, J, C, Best, Count, K: Integer;
  Cost, D: array of array of Integer;
begin
  N := Length(ADb);
  M := Length(AApi);
  SetLength(Cost, N, M);
  SetLength(D, N + 1, M + 1);
  for I := 0 to N - 1 do
    for J := 0 to M - 1 do
      Cost[I][J] := KindCost[WordKind(ADb[I], AApi[J])];
  D[0][0] := 0;
  for I := 1 to N do
    D[I][0] := I * GapCost;
  for J := 1 to M do
    D[0][J] := J * GapCost;
  for I := 1 to N do
    for J := 1 to M do
    begin
      Best := D[I - 1][J - 1] + Cost[I - 1][J - 1];
      C := D[I - 1][J] + GapCost;
      if C < Best then
        Best := C;
      C := D[I][J - 1] + GapCost;
      if C < Best then
        Best := C;
      D[I][J] := Best;
    end;
  SetLength(ADbIndex, N + M);
  SetLength(AApiIndex, N + M);
  Count := 0;
  I := N;
  J := M;
  while (I > 0) or (J > 0) do
  begin
    if (I > 0) and (J > 0) and
      (D[I][J] = D[I - 1][J - 1] + Cost[I - 1][J - 1]) then
    begin
      ADbIndex[Count] := I - 1;
      AApiIndex[Count] := J - 1;
      Dec(I);
      Dec(J);
    end
    else if (I > 0) and (D[I][J] = D[I - 1][J] + GapCost) then
    begin
      ADbIndex[Count] := I - 1;
      AApiIndex[Count] := -1;
      Dec(I);
    end
    else
    begin
      ADbIndex[Count] := -1;
      AApiIndex[Count] := J - 1;
      Dec(J);
    end;
    Inc(Count);
  end;
  SetLength(ADbIndex, Count);
  SetLength(AApiIndex, Count);
  for K := 0 to Count div 2 - 1 do
  begin
    C := ADbIndex[K];
    ADbIndex[K] := ADbIndex[Count - 1 - K];
    ADbIndex[Count - 1 - K] := C;
    C := AApiIndex[K];
    AApiIndex[K] := AApiIndex[Count - 1 - K];
    AApiIndex[Count - 1 - K] := C;
  end;
end;

{ Compares one verse: category, tags and the list of changed words }
procedure ClassifyVerse(const AKey, ADbText, AApiText: string;
  out ADiff: TVerseDiff);
var
  DbLetters, ApiLetters: TCodePoints;
  DbBody, ApiBody, DbRest, ApiRest: string;
  DbWords, ApiWords: TWordArray;
  DbViews, ApiViews: TWordViews;
  DbIndex, ApiIndex: TIntArray;
  I, J, K, N: Integer;
begin
  ADiff.Key := AKey;
  ADiff.DbMissing := False;
  ADiff.Category := catIdentical;
  ADiff.Tags := [];
  ADiff.DbText := ADbText;
  ADiff.ApiText := AApiText;
  SetLength(ADiff.Changes, 0);

  DbLetters := TextView(ADbText, []);
  ApiLetters := TextView(AApiText, []);
  if ContainsSeq(DbLetters, BismillahCP) or ContainsSeq(ApiLetters, BismillahCP) then
    Include(ADiff.Tags, tagBismillah);
  if ADbText = AApiText then
    Exit;

  // The basmala prefix is judged on its own: it never counts as a change of
  // the verse body.
  DbBody := ADbText;
  ApiBody := AApiText;
  if HasBasmalaPrefix(DbLetters) and HasBasmalaPrefix(ApiLetters) then
  begin
    DbRest := StripBasmala(ADbText);
    ApiRest := StripBasmala(AApiText);
    if (DbRest <> '') and (ApiRest <> '') then
    begin
      if DbRest = ApiRest then
      begin
        ADiff.Category := catBismillah;
        Exit;
      end;
      DbBody := DbRest;
      ApiBody := ApiRest;
    end;
  end
  else if HasBasmalaPrefix(DbLetters) then
  begin
    DbRest := StripBasmala(ADbText);
    if DbRest = AApiText then
    begin
      ADiff.Category := catBismillah;
      Exit;
    end;
    if DbRest <> '' then
      DbBody := DbRest;
  end
  else if HasBasmalaPrefix(ApiLetters) then
  begin
    ApiRest := StripBasmala(AApiText);
    if ApiRest = ADbText then
    begin
      ADiff.Category := catBismillah;
      Exit;
    end;
    if ApiRest <> '' then
      ApiBody := ApiRest;
  end;

  // Layers, most severe first.
  DbLetters := TextView(DbBody, []);
  ApiLetters := TextView(ApiBody, []);
  if not SameSeq(DbLetters, ApiLetters) then
  begin
    if HamzaEquiv(TextView(DbBody, [voSpaces]), TextView(ApiBody, [voSpaces])) then
      ADiff.Category := catHamza
    else
      ADiff.Category := catLetter;
  end
  else if not SameSeq(TextView(DbBody, [voMarks, voCanonical]),
    TextView(ApiBody, [voMarks, voCanonical])) then
    ADiff.Category := catDiacritics
  else
  begin
    ADiff.Category := catCombining;
    if SameSeq(TextView(DbBody, [voMarks, voSuperscript, voCanonical]),
      TextView(ApiBody, [voMarks, voSuperscript, voCanonical])) and
      not SameSeq(TextView(DbBody, [voMarks, voSuperscript]),
      TextView(ApiBody, [voMarks, voSuperscript])) then
      Include(ADiff.Tags, tagMarkOrder);
  end;

  // Informational tags.
  if SameSeq(DbLetters, ApiLetters) and
    (CountSuperscriptAlefs(DbBody) <> CountSuperscriptAlefs(ApiBody)) then
    Include(ADiff.Tags, tagSuperscriptAlef);
  if CountServiceMarks(ADbText) <> CountServiceMarks(AApiText) then
    Include(ADiff.Tags, tagWaqf);
  DbWords := SplitWords(DbBody);
  ApiWords := SplitWords(ApiBody);
  if Length(DbWords) <> Length(ApiWords) then
    Include(ADiff.Tags, tagWhitespace);

  // Changed words.
  BuildWordViews(DbWords, DbViews);
  BuildWordViews(ApiWords, ApiViews);
  AlignWords(DbViews, ApiViews, DbIndex, ApiIndex);
  SetLength(ADiff.Changes, Length(DbIndex));
  N := 0;
  for K := 0 to High(DbIndex) do
  begin
    I := DbIndex[K];
    J := ApiIndex[K];
    if (I >= 0) and (J >= 0) and (DbWords[I] = ApiWords[J]) then
      Continue;
    if (I < 0) or (J < 0) then
    begin
      ADiff.Changes[N].DbOnly := I >= 0;
      ADiff.Changes[N].ApiOnly := J >= 0;
      ADiff.Changes[N].DbWord := '';
      ADiff.Changes[N].ApiWord := '';
      if I >= 0 then
        ADiff.Changes[N].DbWord := DbWords[I];
      if J >= 0 then
        ADiff.Changes[N].ApiWord := ApiWords[J];
      ADiff.Changes[N].Kind := dkLetter;
    end
    else
    begin
      ADiff.Changes[N].DbOnly := False;
      ADiff.Changes[N].ApiOnly := False;
      ADiff.Changes[N].DbWord := DbWords[I];
      ADiff.Changes[N].ApiWord := ApiWords[J];
      ADiff.Changes[N].Kind := WordKind(DbViews[I], ApiViews[J]);
    end;
    Inc(N);
  end;
  SetLength(ADiff.Changes, N);
end;

{ ---------------------------------------------------------------- files }

function LoadTextFile(const AFileName: string): string;
var
  Stream: TFileStream;
begin
  Stream := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result, Stream.Size);
    if Stream.Size > 0 then
      Stream.ReadBuffer(Result[1], Stream.Size);
  finally
    Stream.Free;
  end;
end;

{ Writes ALines as UTF-8 without BOM, LF line ends; creates the folder }
procedure SaveTextFile(const AFileName: string; const ALines: TStrings);
var
  Stream: TFileStream;
  I: Integer;
  S: string;
begin
  if (ExtractFileDir(AFileName) <> '') and
    not DirectoryExists(ExtractFileDir(AFileName)) then
    if not ForceDirectories(ExtractFileDir(AFileName)) then
      Fail(Format('Cannot create folder %s', [ExtractFileDir(AFileName)]));
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    for I := 0 to ALines.Count - 1 do
    begin
      S := ALines[I] + #10;
      Stream.WriteBuffer(S[1], Length(S));
    end;
  finally
    Stream.Free;
  end;
end;

{ Splits ALine at tabs }
function SplitFields(const ALine: string): TWordArray;
var
  P: Integer;
  Rest: string;
begin
  Result := nil;
  Rest := ALine;
  repeat
    P := Pos(#9, Rest);
    SetLength(Result, Length(Result) + 1);
    if P > 0 then
    begin
      Result[High(Result)] := Copy(Rest, 1, P - 1);
      Delete(Rest, 1, P);
    end
    else
      Result[High(Result)] := Rest;
  until P = 0;
end;

{ Undoes the escaping of `mysql --batch` (\n, \t, \\ ...) in a field value }
function UnescapeBatch(const AText: string): string;
var
  I: Integer;
begin
  Result := AText;
  if Pos('\', AText) = 0 then
    Exit;
  Result := '';
  I := 1;
  while I <= Length(AText) do
    if (AText[I] = '\') and (I < Length(AText)) then
    begin
      case AText[I + 1] of
        '0': Result := Result + #0;
        'b': Result := Result + #8;
        'n': Result := Result + #10;
        'r': Result := Result + #13;
        't': Result := Result + #9;
        'Z': Result := Result + #26;
      else
        Result := Result + AText[I + 1];
      end;
      Inc(I, 2);
    end
    else
    begin
      Result := Result + AText[I];
      Inc(I);
    end;
end;

{ Reads the `mysql --batch` export: an optional header line, then one row
  per verse, fields SuraNumber, AyatNumber, QText separated by tabs. Fails
  on a malformed row or a key outside the canon of the Quran. }
procedure ReadExport(const AFileName: string; out AByIndex: TDbVerses;
  out ACount, ASurahs: Integer);
var
  Content, Line: string;
  Fields: TWordArray;
  LineNo, P, Sura, Aya, Idx, S: Integer;
  Seen: array[1..QURAN_CHAPTER_COUNT] of Boolean;
begin
  Content := LoadTextFile(AFileName);
  if (Length(Content) >= 3) and (Content[1] = #$EF) and
    (Content[2] = #$BB) and (Content[3] = #$BF) then
    Delete(Content, 1, 3);
  SetLength(AByIndex, QURAN_VERSE_COUNT);
  for S := 1 to QURAN_CHAPTER_COUNT do
    Seen[S] := False;
  ACount := 0;
  LineNo := 0;
  while Length(Content) > 0 do
  begin
    P := Pos(#10, Content);
    if P > 0 then
    begin
      Line := Copy(Content, 1, P - 1);
      Delete(Content, 1, P);
    end
    else
    begin
      Line := Content;
      Content := '';
    end;
    Inc(LineNo);
    while (Line <> '') and (Line[Length(Line)] = #13) do
      Delete(Line, Length(Line), 1);
    if Line = '' then
      Continue;
    Fields := SplitFields(Line);
    if (LineNo = 1) and not TryStrToInt(Fields[0], Sura) then
      Continue;
    if Length(Fields) <> 3 then
      Fail(Format('%s, line %d: expected 3 tab-separated fields (SuraNumber, AyatNumber, QText), found %d',
        [AFileName, LineNo, Length(Fields)]));
    if not TryStrToInt(Fields[0], Sura) or not TryStrToInt(Fields[1], Aya) then
      Fail(Format('%s, line %d: SuraNumber and AyatNumber must be numbers',
        [AFileName, LineNo]));
    if (Sura < 1) or (Sura > QURAN_CHAPTER_COUNT) or (Aya < 1) or
      (Aya > QURAN_VERSE_COUNTS[Sura]) then
      Fail(Format('%s, line %d: %d:%d is not a verse of the Quran',
        [AFileName, LineNo, Sura, Aya]));
    Idx := QuranVerseKeyToGlobalIndex(QuranVerseKey(Sura, Aya)) - 1;
    if AByIndex[Idx].Sura <> 0 then
      Fail(Format('%s, line %d: duplicate row for %d:%d',
        [AFileName, LineNo, Sura, Aya]));
    AByIndex[Idx].Sura := Sura;
    AByIndex[Idx].Aya := Aya;
    AByIndex[Idx].Text := UnescapeBatch(Fields[2]);
    Seen[Sura] := True;
    Inc(ACount);
  end;
  ASurahs := 0;
  for S := 1 to QURAN_CHAPTER_COUNT do
    if Seen[S] then
      Inc(ASurahs);
  if ACount = 0 then
    Fail(Format('%s: no verses found', [AFileName]));
end;

{ --------------------------------------------------------------- output }

{ Cell text of a Markdown table }
function MdEscape(const AText: string): string;
begin
  Result := StringReplace(AText, '|', '\|', [rfReplaceAll]);
  Result := StringReplace(Result, #13, '', [rfReplaceAll]);
  Result := StringReplace(Result, #10, '<br>', [rfReplaceAll]);
end;

{ JSON string literal; the text stays UTF-8 }
function JsonString(const AText: string): string;
var
  I: Integer;
begin
  Result := '"';
  for I := 1 to Length(AText) do
  case Byte(AText[I]) of
    8: Result := Result + '\b';
    9: Result := Result + '\t';
    10: Result := Result + '\n';
    12: Result := Result + '\f';
    13: Result := Result + '\r';
    34: Result := Result + '\"';
    92: Result := Result + '\\';
  else
    if Byte(AText[I]) < $20 then
      Result := Result + '\u00' + LowerCase(IntToHex(Byte(AText[I]), 2))
    else
      Result := Result + AText[I];
  end;
  Result := Result + '"';
end;

{ MySQL string literal body, without the quotes: quotes are doubled,
  backslashes and control characters escaped }
function SqlString(const AText: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to Length(AText) do
    case AText[I] of
      #0: Result := Result + '\0';
      #8: Result := Result + '\b';
      #9: Result := Result + '\t';
      #10: Result := Result + '\n';
      #13: Result := Result + '\r';
      #26: Result := Result + '\Z';
      '\': Result := Result + '\\';
      '''': Result := Result + '''''';
    else
      Result := Result + AText[I];
    end;
end;

procedure Summarize(const ADiffs: TVerseDiffs; out ASummary: TSummary);
var
  I: Integer;
  T: TTag;
begin
  FillChar(ASummary, SizeOf(ASummary), 0);
  ASummary.Total := Length(ADiffs);
  for I := 0 to High(ADiffs) do
  begin
    if ADiffs[I].DbMissing then
      Inc(ASummary.Missing)
    else if ADiffs[I].Category = catIdentical then
      Inc(ASummary.Identical)
    else
      Inc(ASummary.CategoryCounts[ADiffs[I].Category]);
    for T := Low(TTag) to High(TTag) do
      if T in ADiffs[I].Tags then
        Inc(ASummary.TagCounts[T]);
  end;
  ASummary.Different := ASummary.Total - ASummary.Identical;
end;

{ Change list of one verse for the Markdown table }
function FormatChanges(const AChanges: TChanges): string;
var
  I: Integer;
  S: string;
begin
  Result := '';
  for I := 0 to High(AChanges) do
  begin
    if AChanges[I].DbOnly then
      S := '- ' + AChanges[I].DbWord
    else if AChanges[I].ApiOnly then
      S := '+ ' + AChanges[I].ApiWord
    else
      S := AChanges[I].DbWord + ' ' + Arrow + ' ' + AChanges[I].ApiWord +
        ' (' + KindNames[AChanges[I].Kind] + ')';
    if I > 0 then
      Result := Result + '; ';
    Result := Result + MdEscape(S);
  end;
end;

procedure WriteMarkdown(const AFileName: string; const ADiffs: TVerseDiffs;
  const ASummary: TSummary; const AInfo: TRunInfo);
var
  L: TStringList;
  I: Integer;
  C: TCategory;
  T: TTag;
  S, Was, Keys: string;
begin
  L := TStringList.Create;
  try
    L.Add('# quran_sync check report');
    L.Add('');
    L.Add('| | |');
    L.Add('| --- | --- |');
    L.Add('| DB export | `' + MdEscape(AInfo.InFile) + '` - ' +
      IntToStr(AInfo.DbVerses) + ' verses, ' + IntToStr(AInfo.DbSurahs) + ' surahs |');
    L.Add('| Reference | Quran.com API v4, `quran/verses/imlaei` (Imlaei) - ' +
      IntToStr(AInfo.ApiVerses) + ' of ' + IntToStr(QURAN_VERSE_COUNT) + ' verses |');
    if AInfo.BismillahInline then
      L.Add('| Bismillah | `inline`: basmala of 1:1 prefixed to the first verse of every surah but 1 and 9 |')
    else
      L.Add('| Bismillah | reference text as is, no basmala prefix |');
    L.Add('| Generated | ' + AInfo.Stamp + ' (local time) |');
    L.Add('');
    L.Add('## Summary');
    L.Add('');
    L.Add('| Status | Verses |');
    L.Add('| --- | ---: |');
    L.Add('| Compared | ' + IntToStr(ASummary.Total) + ' |');
    L.Add('| Identical character by character | ' + IntToStr(ASummary.Identical) + ' |');
    L.Add('| Different | ' + IntToStr(ASummary.Different) + ' |');
    L.Add('| of them missing in the export | ' + IntToStr(ASummary.Missing) + ' |');
    L.Add('');
    L.Add('### Differences by category');
    L.Add('');
    L.Add('Every differing verse carries the first of these tests that fails, most severe first.');
    L.Add('');
    L.Add('| Category | Verses | Meaning |');
    L.Add('| --- | ---: | --- |');
    for C := catLetter to catBismillah do
      L.Add('| `' + CategoryNames[C] + '` | ' + IntToStr(ASummary.CategoryCounts[C]) +
        ' | ' + CategoryDescriptions[C] + ' |');
    L.Add('');
    L.Add('### Tags');
    L.Add('');
    L.Add('Informational; a verse can carry several.');
    L.Add('');
    L.Add('| Tag | Verses | Meaning |');
    L.Add('| --- | ---: | --- |');
    for T := Low(TTag) to High(TTag) do
      L.Add('| `' + TagNames[T] + '` | ' + IntToStr(ASummary.TagCounts[T]) +
        ' | ' + TagDescriptions[T] + ' |');
    L.Add('');
    Keys := '';
    for I := 0 to High(ADiffs) do
      if tagBismillah in ADiffs[I].Tags then
      begin
        if Keys <> '' then
          Keys := Keys + ', ';
        Keys := Keys + ADiffs[I].Key;
      end;
    L.Add('### Bismillah');
    L.Add('');
    L.Add('- Verses whose difference is the basmala prefix alone: ' +
      IntToStr(ASummary.CategoryCounts[catBismillah]) + '.');
    L.Add('- Verses containing the basmala phrase (detector): ' + Keys + '.');
    L.Add('');
    L.Add('## Differences');
    L.Add('');
    L.Add('| Ayah | Was (DB) | Became (API) | Category | Changes |');
    L.Add('| --- | --- | --- | --- | --- |');
    for I := 0 to High(ADiffs) do
      if ADiffs[I].Category <> catIdentical then
      begin
        if ADiffs[I].DbMissing then
        begin
          Was := '*(missing in the export)*';
          S := 'missing';
        end
        else
        begin
          Was := ADiffs[I].DbText;
          S := CategoryNames[ADiffs[I].Category];
        end;
        L.Add('| ' + ADiffs[I].Key + ' | ' + MdEscape(Was) + ' | ' +
          MdEscape(ADiffs[I].ApiText) + ' | ' + S + ' | ' +
          FormatChanges(ADiffs[I].Changes) + ' |');
      end;
    SaveTextFile(AFileName, L);
  finally
    L.Free;
  end;
end;

procedure WriteJsonReport(const AFileName: string; const ADiffs: TVerseDiffs;
  const ASummary: TSummary; const AInfo: TRunInfo);
var
  L: TStringList;
  I, K, N, Emitted: Integer;
  C: TCategory;
  T: TTag;
  S, Tags, Changes: string;
begin
  L := TStringList.Create;
  try
    if AInfo.BismillahInline then
      S := 'inline'
    else
      S := 'none';
    L.Add('{');
    L.Add('  "tool": "quran_sync",');
    L.Add('  "generated": ' + JsonString(AInfo.Stamp + ' (local time)') + ',');
    L.Add('  "bismillah": ' + JsonString(S) + ',');
    L.Add('  "source": {');
    L.Add('    "file": ' + JsonString(AInfo.InFile) + ',');
    L.Add('    "verses": ' + IntToStr(AInfo.DbVerses) + ',');
    L.Add('    "surahs": ' + IntToStr(AInfo.DbSurahs));
    L.Add('  },');
    L.Add('  "reference": {');
    L.Add('    "url": ' + JsonString(QURAN_API_URL + '/quran/verses/imlaei') + ',');
    L.Add('    "script": "imlaei",');
    L.Add('    "verses": ' + IntToStr(AInfo.ApiVerses) + ',');
    L.Add('    "expected_verses": ' + IntToStr(QURAN_VERSE_COUNT));
    L.Add('  },');
    L.Add('  "summary": {');
    L.Add('    "total": ' + IntToStr(ASummary.Total) + ',');
    L.Add('    "identical": ' + IntToStr(ASummary.Identical) + ',');
    L.Add('    "different": ' + IntToStr(ASummary.Different) + ',');
    L.Add('    "missing": ' + IntToStr(ASummary.Missing) + ',');
    L.Add('    "categories": {');
    for C := catLetter to catBismillah do
    begin
      S := '      ' + JsonString(CategoryNames[C]) + ': ' +
        IntToStr(ASummary.CategoryCounts[C]);
      if C <> catBismillah then
        S := S + ',';
      L.Add(S);
    end;
    L.Add('    },');
    L.Add('    "tags": {');
    for T := Low(TTag) to High(TTag) do
    begin
      S := '      ' + JsonString(TagNames[T]) + ': ' + IntToStr(ASummary.TagCounts[T]);
      if T <> High(TTag) then
        S := S + ',';
      L.Add(S);
    end;
    L.Add('    }');
    L.Add('  },');
    S := '';
    for I := 0 to High(ADiffs) do
      if ADiffs[I].DbMissing then
      begin
        if S <> '' then
          S := S + ', ';
        S := S + JsonString(ADiffs[I].Key);
      end;
    L.Add('  "missing_in_db": [' + S + '],');
    S := '';
    for I := 0 to High(ADiffs) do
      if tagBismillah in ADiffs[I].Tags then
      begin
        if S <> '' then
          S := S + ', ';
        S := S + JsonString(ADiffs[I].Key);
      end;
    L.Add('  "bismillah_verses": [' + S + '],');
    N := 0;
    for I := 0 to High(ADiffs) do
      if ADiffs[I].Category <> catIdentical then
        Inc(N);
    L.Add('  "differences": [');
    Emitted := 0;
    for I := 0 to High(ADiffs) do
      if ADiffs[I].Category <> catIdentical then
      begin
        L.Add('    {');
        L.Add('      "key": ' + JsonString(ADiffs[I].Key) + ',');
        if ADiffs[I].DbMissing then
          S := 'missing'
        else
          S := CategoryNames[ADiffs[I].Category];
        L.Add('      "category": ' + JsonString(S) + ',');
        Tags := '';
        for T := Low(TTag) to High(TTag) do
          if T in ADiffs[I].Tags then
          begin
            if Tags <> '' then
              Tags := Tags + ', ';
            Tags := Tags + JsonString(TagNames[T]);
          end;
        L.Add('      "tags": [' + Tags + '],');
        if ADiffs[I].DbMissing then
          L.Add('      "db": null,')
        else
          L.Add('      "db": ' + JsonString(ADiffs[I].DbText) + ',');
        L.Add('      "api": ' + JsonString(ADiffs[I].ApiText) + ',');
        Changes := '';
        for K := 0 to High(ADiffs[I].Changes) do
        begin
          if K > 0 then
            Changes := Changes + ', ';
          if ADiffs[I].Changes[K].DbOnly then
            Changes := Changes + '{"db": ' + JsonString(ADiffs[I].Changes[K].DbWord) +
              ', "api": null, "kind": "removed"}'
          else if ADiffs[I].Changes[K].ApiOnly then
            Changes := Changes + '{"db": null, "api": ' + JsonString(ADiffs[I].Changes[K].ApiWord) +
              ', "kind": "added"}'
          else
            Changes := Changes + '{"db": ' + JsonString(ADiffs[I].Changes[K].DbWord) +
              ', "api": ' + JsonString(ADiffs[I].Changes[K].ApiWord) +
              ', "kind": ' + JsonString(KindNames[ADiffs[I].Changes[K].Kind]) + '}';
        end;
        L.Add('      "changes": [' + Changes + ']');
        Inc(Emitted);
        if Emitted < N then
          L.Add('    },')
        else
          L.Add('    }');
      end;
    L.Add('  ]');
    L.Add('}');
    SaveTextFile(AFileName, L);
  finally
    L.Free;
  end;
end;

procedure WriteSql(const AFileName: string; const AVerses: TQuranVerseList;
  const AInfo: TRunInfo);
var
  L: TStringList;
  I, Rows, Sura, Aya: Integer;
  VerseText, Basmala, Terminator: string;
begin
  Basmala := AVerses[0].Text(qsImlaei);
  L := TStringList.Create;
  try
    L.Add('-- quran_sync: table `arab` := Quran.com API v4, quran/verses/imlaei (' +
      AInfo.Stamp + ', local time)');
    if AInfo.BismillahInline then
      L.Add('-- The basmala of 1:1 is prefixed to the first verse of every surah but 1 and 9.');
    L.Add('-- `id` is left to AUTO_INCREMENT: TRUNCATE restarts it at 1.');
    L.Add('SET NAMES utf8mb4;');
    L.Add('TRUNCATE TABLE `arab`;');
    Rows := 0;
    for I := 0 to AVerses.Count - 1 do
    begin
      if Rows = 0 then
        L.Add('INSERT INTO `arab` (SuraNumber, AyatNumber, QText) VALUES');
      QuranParseVerseKey(AVerses[I].VerseKey, Sura, Aya);
      VerseText := AVerses[I].Text(qsImlaei);
      if AInfo.BismillahInline and (Aya = 1) and (Sura <> 1) and (Sura <> 9) then
        VerseText := Basmala + ' ' + VerseText;
      if (Rows + 1 = SQL_ROWS_PER_INSERT) or (I = AVerses.Count - 1) then
        Terminator := ';'
      else
        Terminator := ',';
      L.Add(Format('(%d,%d,''%s'')%s', [Sura, Aya, SqlString(VerseText), Terminator]));
      Inc(Rows);
      if Rows = SQL_ROWS_PER_INSERT then
        Rows := 0;
    end;
    SaveTextFile(AFileName, L);
  finally
    L.Free;
  end;
end;

{ ---------------------------------------------------------- command line }

procedure PrintUsage;
begin
  WriteLn('Usage:');
  WriteLn('  quran_sync --in <export.tsv> [--check] [--report <out.md>]');
  WriteLn('              [--report-json <out.json>] [--sql <out.sql>]');
  WriteLn('              [--bismillah inline|none]');
  WriteLn('');
  WriteLn('  --in <file>        table `arab` exported by `mysql --batch` as TSV:');
  WriteLn('                     SuraNumber, AyatNumber, QText (header line allowed)');
  WriteLn('  --check            compare the export with the Quran.com text (Imlaei)');
  WriteLn('                     and print a summary');
  WriteLn('  --report <file>    write the Markdown report of the check');
  WriteLn('  --report-json <f>  write the same report as JSON');
  WriteLn('  --sql <file>       write SQL replacing the table content by the API text');
  WriteLn('  --bismillah <mode> none (default): reference text as is;');
  WriteLn('                     inline: basmala prefixed to the first verse of every');
  WriteLn('                     surah but 1 and 9');
  WriteLn('  --help             this text');
  WriteLn('');
  WriteLn('Exit codes: 0 ok, 1 file / API / data error, 2 command line error.');
end;

function ParseCommandLine(out AOptions: TOptions): Boolean;
var
  I, P: Integer;
  Arg, Value: string;
begin
  Result := True;
  AOptions := Default(TOptions);
  I := 1;
  while I <= ParamCount do
  begin
    Arg := ParamStr(I);
    Value := '';
    P := Pos('=', Arg);
    if P > 0 then
    begin
      Value := Copy(Arg, P + 1, MaxInt);
      Arg := Copy(Arg, 1, P - 1);
    end;
    Arg := LowerCase(Arg);
    if (Arg = '--in') or (Arg = '--report') or (Arg = '--report-json') or
      (Arg = '--sql') or (Arg = '--bismillah') then
    begin
      if Value = '' then
      begin
        Inc(I);
        if I > ParamCount then
        begin
          WriteLn(StdErr, 'quran_sync: ' + Arg + ' expects a value');
          Result := False;
          Exit;
        end;
        Value := ParamStr(I);
      end;
      if Arg = '--in' then
        AOptions.InFile := Value
      else if Arg = '--report' then
        AOptions.ReportFile := Value
      else if Arg = '--report-json' then
        AOptions.ReportJsonFile := Value
      else if Arg = '--sql' then
        AOptions.SqlFile := Value
      else
      begin
        Value := LowerCase(Value);
        if Value = 'inline' then
          AOptions.BismillahInline := True
        else if Value <> 'none' then
        begin
          WriteLn(StdErr, 'quran_sync: --bismillah expects inline or none, got "' + Value + '"');
          Result := False;
          Exit;
        end;
      end;
    end
    else if Arg = '--check' then
      AOptions.Check := True
    else if (Arg = '--help') or (Arg = '-h') or (Arg = '/?') then
      AOptions.Help := True
    else
    begin
      WriteLn(StdErr, 'quran_sync: unknown option ' + Arg);
      Result := False;
      Exit;
    end;
    Inc(I);
  end;
  if AOptions.Help then
    Exit;
  if AOptions.InFile = '' then
  begin
    WriteLn(StdErr, 'quran_sync: --in <export.tsv> is required');
    Result := False;
  end
  else if not AOptions.Check and (AOptions.SqlFile = '') then
  begin
    WriteLn(StdErr, 'quran_sync: nothing to do: pass --check and/or --sql <file>');
    Result := False;
  end
  else if not AOptions.Check and
    ((AOptions.ReportFile <> '') or (AOptions.ReportJsonFile <> '')) then
  begin
    WriteLn(StdErr, 'quran_sync: --report and --report-json need --check');
    Result := False;
  end;
end;

{ ------------------------------------------------------------ reference }

{ The dump must be the whole Quran: an incomplete one must never reach --sql.
  quran/verses/imlaei carries id, verse_key and the text only, so the verses
  are checked by their keys. }
procedure ValidateReference(const AVerses: TQuranVerseList);
var
  I, Idx: Integer;
  Seen: array of Boolean;
begin
  if AVerses.Count <> QURAN_VERSE_COUNT then
    Fail(Format('Quran.com returned %d Imlaei verses, expected %d',
      [AVerses.Count, QURAN_VERSE_COUNT]));
  SetLength(Seen, QURAN_VERSE_COUNT);
  for I := 0 to AVerses.Count - 1 do
  begin
    Idx := 0;
    try
      Idx := QuranVerseKeyToGlobalIndex(AVerses[I].VerseKey) - 1;
    except
      on E: EQuranError do
        Fail('Quran.com returned a bad verse key ' + AVerses[I].VerseKey);
    end;
    if Seen[Idx] then
      Fail('Quran.com returned verse ' + AVerses[I].VerseKey + ' twice');
    Seen[Idx] := True;
    if AVerses[I].Text(qsImlaei) = '' then
      Fail('Quran.com returned an empty text for verse ' + AVerses[I].VerseKey);
  end;
end;

{ ------------------------------------------------------------------ main }

var
  Options: TOptions;
  Info: TRunInfo;
  Db: TDbVerses;
  Client: TQuranClient;
  Verses: TQuranVerseList;
  Diffs: TVerseDiffs;
  Summary: TSummary;
  I, Idx, Sura, Aya: Integer;
  C: TCategory;
  ApiText, Basmala: string;

begin
  {$IFDEF MSWINDOWS}
  SetConsoleOutputCP(65001); // UTF-8 console output
  {$ENDIF}
  Arrow := UTF8Of([$2192]);

  if not ParseCommandLine(Options) then
  begin
    WriteLn('Run quran_sync --help for usage.');
    ExitCode := EXIT_USAGE;
    Exit;
  end;
  if Options.Help then
  begin
    PrintUsage;
    Exit;
  end;

  try
    Info.InFile := Options.InFile;
    Info.BismillahInline := Options.BismillahInline;
    Info.Stamp := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now);
    ReadExport(Options.InFile, Db, Info.DbVerses, Info.DbSurahs);

    Client := TQuranClient.Create;
    try
      Verses := Client.FullQuran(qsImlaei);
      try
        ValidateReference(Verses);
        Info.ApiVerses := Verses.Count;
        Basmala := Verses[0].Text(qsImlaei);

        if Options.SqlFile <> '' then
        begin
          WriteSql(Options.SqlFile, Verses, Info);
          WriteLn('SQL:     ' + Options.SqlFile);
        end;

        if Options.Check then
        begin
          SetLength(Diffs, Verses.Count);
          for I := 0 to Verses.Count - 1 do
          begin
            Idx := QuranVerseKeyToGlobalIndex(Verses[I].VerseKey) - 1;
            QuranParseVerseKey(Verses[I].VerseKey, Sura, Aya);
            ApiText := Verses[I].Text(qsImlaei);
            if Options.BismillahInline and (Aya = 1) and (Sura <> 1) and
              (Sura <> 9) then
              ApiText := Basmala + ' ' + ApiText;
            ClassifyVerse(Verses[I].VerseKey, Db[Idx].Text, ApiText, Diffs[I]);
            Diffs[I].DbMissing := Db[Idx].Sura = 0;
            if Diffs[I].DbMissing then
            begin
              // A verse the export lacks is reported as missing, not analysed.
              Diffs[I].Tags := [];
              SetLength(Diffs[I].Changes, 0);
            end;
          end;
          Summarize(Diffs, Summary);

          WriteLn('quran_sync: ' + IntToStr(Summary.Total) +
            ' verses compared against Quran.com API v4, Imlaei text');
          WriteLn('  identical character by character: ' + IntToStr(Summary.Identical));
          WriteLn('  different: ' + IntToStr(Summary.Different));
          for C := catLetter to catBismillah do
            WriteLn(Format('    %-20s %6d', [CategoryNames[C], Summary.CategoryCounts[C]]));
          WriteLn('  of them missing in the export: ' + IntToStr(Summary.Missing));
          WriteLn('  verses with the basmala phrase (detector): ' +
            IntToStr(Summary.TagCounts[tagBismillah]));
          if Options.ReportFile <> '' then
          begin
            WriteMarkdown(Options.ReportFile, Diffs, Summary, Info);
            WriteLn('Report:  ' + Options.ReportFile);
          end;
          if Options.ReportJsonFile <> '' then
          begin
            WriteJsonReport(Options.ReportJsonFile, Diffs, Summary, Info);
            WriteLn('JSON:    ' + Options.ReportJsonFile);
          end;
        end;
      finally
        Verses.Free;
      end;
    finally
      Client.Free;
    end;
  except
    on E: Exception do
    begin
      WriteLn(StdErr, 'quran_sync: error: ' + E.Message);
      ExitCode := EXIT_ERROR;
    end;
  end;
end.
