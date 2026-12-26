unit MUIClass.Highlighter.C;

{$mode ObjFPC}{$H+}

interface

uses
  AGraphics,
  Types, Classes, SysUtils, Math,
  MUIClass.VarMemo;

type

  { TVMHighC }

  TVMHighC = class(TVMHighlighter)
  public
    procedure UpdateStates(FLines: TStringList); override;
    procedure DrawHighlightedLine(Rp: PRastPort; FLines: TStringList; LineIdx, HScrollFirst, XStart, YPos, VisCols: Integer; FFontSize: TSize); override;
  end;

implementation

const
  C_KEYWORDS: array[0..43] of string = (
    'auto', 'break', 'case', 'char', 'const', 'continue', 'default', 'do',
    'double', 'else', 'enum', 'extern', 'float', 'for', 'goto', 'if',
    'inline', 'int', 'long', 'register', 'restrict', 'return', 'short',
    'signed', 'sizeof', 'static', 'struct', 'switch', 'typedef', 'union',
    'unsigned', 'void', 'volatile', 'while',
    // Typische Amiga-C-Typen (optional, aber sehr praktisch für Amiga-Header)
    'BOOL', 'BYTE', 'UBYTE', 'WORD', 'UWORD', 'LONG', 'ULONG', 'STRPTR', 'APTR', 'VOID'
  );

function IsCKeyword(const WordStr: string): Boolean;
var
  i: Integer;
begin
  // C ist case-sensitiv!
  for i := Low(C_KEYWORDS) to High(C_KEYWORDS) do
    if C_KEYWORDS[i] = WordStr then
      Exit(True);
  Result := False;
end;

{ TVMHighC }

procedure TVMHighC.UpdateStates(FLines: TStringList);
var
  i, PosIdx, Len: Integer;
  State: PtrInt;
  Line: string;
begin
  State := 0;
  for i := 0 to FLines.Count - 1 do
  begin
    Line := FLines[i];
    Len := Length(Line);
    PosIdx := 1;

    while PosIdx <= Len do
    begin
      if State = 1 then // Im mehrzeiligen /* ... */ Kommentar
      begin
        if (PosIdx < Len) and (Line[PosIdx] = '*') and (Line[PosIdx + 1] = '/') then
        begin
          State := 0;
          Inc(PosIdx, 2);
        end
        else
          Inc(PosIdx);
      end
      else if (PosIdx < Len) and (Line[PosIdx] = '/') and (Line[PosIdx + 1] = '/') then
      begin
        Break; // Rest der Zeile ist Zeilenkommentar //
      end
      else if (Line[PosIdx] = '"') or (Line[PosIdx] = '''') then // String "..." oder Char '...' überspringen
      begin
        if Line[PosIdx] = '"' then
        begin
          Inc(PosIdx);
          while PosIdx <= Len do
          begin
            if (Line[PosIdx] = '\') and (PosIdx < Len) then
              Inc(PosIdx, 2) // Escaped Zeichen wie \" oder \\ überspringen
            else if Line[PosIdx] = '"' then
            begin
              Inc(PosIdx);
              Break;
            end
            else
              Inc(PosIdx);
          end;
        end
        else
        begin
          Inc(PosIdx);
          while PosIdx <= Len do
          begin
            if (Line[PosIdx] = '\') and (PosIdx < Len) then
              Inc(PosIdx, 2)
            else if Line[PosIdx] = '''' then
            begin
              Inc(PosIdx);
              Break;
            end
            else
              Inc(PosIdx);
          end;
        end;
      end
      else if (PosIdx < Len) and (Line[PosIdx] = '/') and (Line[PosIdx + 1] = '*') then
      begin
        State := 1;
        Inc(PosIdx, 2);
      end
      else
        Inc(PosIdx);
    end;

    FLines.Objects[i] := TObject(State);
  end;
end;

procedure TVMHighC.DrawHighlightedLine(Rp: PRastPort; FLines: TStringList; LineIdx, HScrollFirst, XStart, YPos, VisCols: Integer; FFontSize: TSize);
var
  PosIdx, StartIdx, Len, ScreenX, CharOffset, DrawLen: Integer;
  State: PtrInt;
  Token, Line: string;
  Pen: LongWord;
  Style: LongWord;
  OnlySpacesBefore: Boolean;
  QuoteChar: Char;
begin
  if not InRange(LineIdx, 0, FLines.Count - 1) then
    Exit;
  Line := FLines[LineIdx];

  Len := Length(Line);
  if Len = 0 then
  begin
    if LineIdx > 0 then
      FLines.Objects[LineIdx] := FLines.Objects[LineIdx - 1];
    Exit;
  end;

  // Startzustand aus dem Ende der vorherigen Zeile holen
  if LineIdx > 0 then
    State := PtrInt(FLines.Objects[LineIdx - 1])
  else
    State := 0;

  PosIdx := 1;
  OnlySpacesBefore := True;

  while PosIdx <= Len do
  begin
    StartIdx := PosIdx;
    Pen := Self.Styles[tkNormal].Pen;
    Style := Self.Styles[tkNormal].FontStyle;

    // Fall A: Wir sind noch in einem mehrzeiligen /* ... */ Kommentar
    if State = 1 then
    begin
      Pen := Self.Styles[tkComment].Pen;
      Style := Self.Styles[tkComment].FontStyle;
      while PosIdx <= Len do
      begin
        if (PosIdx < Len) and (Line[PosIdx] = '*') and (Line[PosIdx + 1] = '/') then
        begin
          Inc(PosIdx, 2);
          State := 0;
          Break;
        end;
        Inc(PosIdx);
      end;
    end
    // Fall B: Zeilenkommentar // ...
    else if (PosIdx < Len) and (Line[PosIdx] = '/') and (Line[PosIdx + 1] = '/') then
    begin
      Pen := Self.Styles[tkComment].Pen;
      Style := Self.Styles[tkComment].FontStyle;
      PosIdx := Len + 1;
    end
    // Fall C: Beginn eines /* ... */ Kommentars
    else if (PosIdx < Len) and (Line[PosIdx] = '/') and (Line[PosIdx + 1] = '*') then
    begin
      Pen := Self.Styles[tkComment].Pen;
      Style := Self.Styles[tkComment].FontStyle;
      Inc(PosIdx, 2);
      State := 1;
      while PosIdx <= Len do
      begin
        if (PosIdx < Len) and (Line[PosIdx] = '*') and (Line[PosIdx + 1] = '/') then
        begin
          Inc(PosIdx, 2);
          State := 0;
          Break;
        end;
        Inc(PosIdx);
      end;
    end
    // Fall D: Präprozessor-Direktive (#include, #define, #ifdef ...)
    else if (Line[PosIdx] = '#') and OnlySpacesBefore then
    begin
      Pen := Self.Styles[tkKeyword].Pen; // Falls du tkDirective hast, hier tkDirective nutzen
      Style := Self.Styles[tkKeyword].FontStyle;
      Inc(PosIdx);
      // Leerzeichen nach # überspringen und das Direktiven-Wort einfärben
      while (PosIdx <= Len) and (Line[PosIdx] in [' ', #9]) do
        Inc(PosIdx);
      while (PosIdx <= Len) and (Line[PosIdx] in ['A'..'Z', 'a'..'z', '_']) do
        Inc(PosIdx);
    end
    // Fall E: C-String "..." oder Zeichenliteral '...'
    else if (Line[PosIdx] = '"') or (Line[PosIdx] = '''') then
    begin
      QuoteChar := Line[PosIdx];
      Pen := Self.Styles[tkString].Pen;
      Style := Self.Styles[tkString].FontStyle;
      Inc(PosIdx);
      while PosIdx <= Len do
      begin
        if (Line[PosIdx] = '\') and (PosIdx < Len) then
          Inc(PosIdx, 2)
        else if Line[PosIdx] = QuoteChar then
        begin
          Inc(PosIdx);
          Break;
        end
        else
          Inc(PosIdx);
      end;
    end
    // Fall F: Bezeichner oder C-Keyword
    else if Line[PosIdx] in ['A'..'Z', 'a'..'z', '_'] then
    begin
      while (PosIdx <= Len) and (Line[PosIdx] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
        Inc(PosIdx);
      Token := Copy(Line, StartIdx, PosIdx - StartIdx);
      if IsCKeyword(Token) then
      begin
        Pen := Self.Styles[tkKeyword].Pen;
        Style := Self.Styles[tkKeyword].FontStyle;
      end;
    end
    // Fall G: Zahlen (Dezimal, Hex 0x..., Float, Suffixe U/L/F)
    else if Line[PosIdx] in ['0'..'9'] then
    begin
      Pen := Self.Styles[tkNumber].Pen;
      Style := Self.Styles[tkNumber].FontStyle;
      Inc(PosIdx);
      while (PosIdx <= Len) and (Line[PosIdx] in ['0'..'9', 'A'..'F', 'a'..'f', 'x', 'X', '.', 'u', 'U', 'l', 'L']) do
        Inc(PosIdx);
    end
    // Fall H: Leerzeichen & restliche Zeichen (Operatoren, Klammern, Semikolon)
    else
    begin
      while (PosIdx <= Len) and not (Line[PosIdx] in ['A'..'Z', 'a'..'z', '_', '0'..'9', '"', '''', '/', '#']) do
      begin
        if not (Line[PosIdx] in [' ', #9]) then
          OnlySpacesBefore := False;
        Inc(PosIdx);
      end;
      if PosIdx = StartIdx then
        Inc(PosIdx);
    end;

    // Merken, ob vor dem nächsten Token schon sichtbare Zeichen kamen
    if not (Line[StartIdx] in [' ', #9]) then
      OnlySpacesBefore := False;

    // Sichtbaren Teil des Tokens unter Berücksichtigung von HScrollFirst zeichnen
    if PosIdx > HScrollFirst + 1 then
    begin
      CharOffset := Max(0, (HScrollFirst + 1) - StartIdx);
      DrawLen := (PosIdx - StartIdx) - CharOffset;
      ScreenX := XStart + ((StartIdx + CharOffset - 1 - HScrollFirst) * FFontSize.cx);

      // Rechts abschneiden, falls über den sichtbaren Bereich hinaus
      if (StartIdx + CharOffset - 1 - HScrollFirst) + DrawLen > VisCols + 1 then
        DrawLen := (VisCols + 1) - (StartIdx + CharOffset - 1 - HScrollFirst);

      if DrawLen > 0 then
      begin
        SetAPen(Rp, Pen);
        SetSoftStyle(Rp, Style, AskSoftStyle(Rp));
        GfxMove(Rp, ScreenX, YPos);
        GfxText(Rp, PChar(@Line[StartIdx + CharOffset]), DrawLen);
      end;
    end;
  end;

  // Stil am Zeilenende zurücksetzen und End-Zustand für die nächste Zeile speichern
  SetSoftStyle(Rp, FS_NORMAL, AskSoftStyle(Rp));
  FLines.Objects[LineIdx] := TObject(State);
end;

end.
