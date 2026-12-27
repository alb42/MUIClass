unit MUIClass.Highlighter.Pascal;

{$mode ObjFPC}{$H+}

interface

uses
  AGraphics,
  Types, Classes, SysUtils, Math,
  MUIClass.VarMemo;

type

  { TVMHighPascal }

  TVMHighPascal = class(TVMHighlighter)
  protected
    class function GetName: string; override;
  public
    procedure UpdateStates(FLines: TStringList); override;
    procedure DrawHighlightedLine(Rp: PRastPort; FLines: TStringList; LineIdx, HScrollFirst, XStart, YPos, VisCols: Integer; FFontSize: TSize); override;
  end;



implementation

const
  PASCAL_KEYWORDS: array[0..52] of string = (
    'and', 'array', 'as', 'begin', 'case', 'class', 'const', 'constructor',
    'destructor', 'div', 'do', 'downto', 'else', 'end', 'except', 'exit',
    'finally', 'for', 'function', 'if', 'implementation', 'in', 'inherited',
    'interface', 'is', 'mod', 'nil', 'not', 'object', 'of', 'or', 'out',
    'override', 'private', 'procedure', 'program', 'property', 'public',
    'record', 'repeat', 'shl', 'shr', 'then', 'to', 'try', 'type', 'unit',
    'until', 'uses', 'var', 'while', 'with', 'xor'
  );

function IsPascalKeyword(const WordStr: string): Boolean;
var
  LowerW: string;
  i: Integer;
begin
  LowerW := LowerCase(WordStr);
  for i := Low(PASCAL_KEYWORDS) to High(PASCAL_KEYWORDS) do
    if PASCAL_KEYWORDS[i] = LowerW then
      Exit(True);
  Result := False;
end;


{ TVMHighPascal }

class function TVMHighPascal.GetName: string;
begin
  Result:= 'Pascal';
end;

procedure TVMHighPascal.UpdateStates(FLines: TStringList);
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
      if State = 1 then // Inside a { ... }-comment
      begin
        if Line[PosIdx] = '}' then
          State := 0;
        Inc(PosIdx);
      end
      else if State = 2 then // Inside a (* ... *)-comment
      begin
        if (PosIdx < Len) and (Line[PosIdx] = '*') and (Line[PosIdx + 1] = ')') then
        begin
          State := 0;
          Inc(PosIdx, 2);
        end
        else
          Inc(PosIdx);
      end
      else if (PosIdx < Len) and (Line[PosIdx] = '/') and (Line[PosIdx + 1] = '/') then
      begin
        Break; // rest of the line is comment //
      end
      else if Line[PosIdx] = '''' then // skip String '...'
      begin
        Inc(PosIdx);
        while PosIdx <= Len do
        begin
          if Line[PosIdx] = '''' then
          begin
            Inc(PosIdx);
            if (PosIdx <= Len) and (Line[PosIdx] = '''') then
              Inc(PosIdx)
            else
              Break;
          end
          else
            Inc(PosIdx);
        end;
      end
      else if Line[PosIdx] = '{' then
      begin
        State := 1;
        Inc(PosIdx);
      end
      else if (PosIdx < Len) and (Line[PosIdx] = '(') and (Line[PosIdx + 1] = '*') then
      begin
        State := 2;
        Inc(PosIdx, 2);
      end
      else
        Inc(PosIdx);
    end;

    FLines.Objects[i] := TObject(State);
  end;
end;


procedure TVMHighPascal.DrawHighlightedLine(Rp: PRastPort; FLines: TStringList; LineIdx, HScrollFirst, XStart, YPos, VisCols: Integer; FFontSize: TSize);
var
  PosIdx, StartIdx, Len, ScreenX, CharOffset, DrawLen: Integer;
  State: PtrInt;
  Token, Line: string;
  TokenType: TVMTokenKind;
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

  // Read the inital state from the Flines, previous line
  if LineIdx > 0 then
    State := PtrInt(FLines.Objects[LineIdx - 1])
  else
    State := 0;
  //
  PosIdx := 1;
  while PosIdx <= Len do
  begin
    StartIdx := PosIdx;
    TokenType := tkNormal;

    // Case A: We are still in a multi line comment { ... }
    if State = 1 then
    begin
      TokenType := tkComment;
      while (PosIdx <= Len) and (Line[PosIdx] <> '}') do
        Inc(PosIdx);
      if PosIdx <= Len then
      begin
        Inc(PosIdx); // '}' include the closing braket
        State := 0;
      end;
    end
    // Case A: We are still in a multi line comment (* ... *)
    else if State = 2 then
    begin
      TokenType := tkComment;
      while (PosIdx <= Len) do
      begin
        if (PosIdx < Len) and (Line[PosIdx] = '*') and (Line[PosIdx + 1] = ')') then
        begin
          Inc(PosIdx, 2);
          State := 0;
          Break;
        end;
        Inc(PosIdx);
      end;
    end
    // Case C: line end comment // ...
    else if (PosIdx < Len) and (Line[PosIdx] = '/') and (Line[PosIdx + 1] = '/') then
    begin
      TokenType := tkComment;
      PosIdx := Len + 1;
    end
    // Case D: Start of a new  { ... }-comment or  {$mode ...} Compiler directive...)
    else if Line[PosIdx] = '{' then
    begin
      if (PosIdx + 1 <= Len) and (Line[PosIdx + 1] = '$') then
        TokenType := tkDirective
      else
        TokenType := tkComment;
      Inc(PosIdx);
      while (PosIdx <= Len) and (Line[PosIdx] <> '}') do
        Inc(PosIdx);
      if PosIdx <= Len then
        Inc(PosIdx)
      else
        State := 1; // Its a multiline comment!
    end
    // Case E: Start of a new (* ... *)-Comment
    else if (PosIdx < Len) and (Line[PosIdx] = '(') and (Line[PosIdx + 1] = '*') then
    begin
      TokenType := tkComment;
      Inc(PosIdx, 2);
      State := 2;
      while PosIdx <= Len do
      begin
        if (PosIdx < Len) and (Line[PosIdx] = '*') and (Line[PosIdx + 1] = ')') then
        begin
          Inc(PosIdx, 2);
          State := 0;
          Break;
        end;
        Inc(PosIdx);
      end;
    end
    // Case F: Pascal-String '...'
    else if Line[PosIdx] = '''' then
    begin
      TokenType := tkString;
      Inc(PosIdx);
      while (PosIdx <= Len) do
      begin
        if Line[PosIdx] = '''' then
        begin
          Inc(PosIdx);
          // Double '' ignore inside a string
          if (PosIdx <= Len) and (Line[PosIdx] = '''') then
            Inc(PosIdx)
          else
            Break;
        end
        else
          Inc(PosIdx);
      end;
    end
    // Case G: Keywords
    else if Line[PosIdx] in ['A'..'Z', 'a'..'z', '_'] then
    begin
      while (PosIdx <= Len) and (Line[PosIdx] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
        Inc(PosIdx);
      Token := Copy(Line, StartIdx, PosIdx - StartIdx);
      if IsPascalKeyword(Token) then
      begin
        TokenType := tkKeyword;
      end;
    end
    // Case H: Numbers / Hex ($..) / Char-Codes (#..)
    else if Line[PosIdx] in ['0'..'9', '$', '#'] then
    begin
      TokenType := tkNumber;
      Inc(PosIdx);
      while (PosIdx <= Len) and (Line[PosIdx] in ['0'..'9', 'A'..'F', 'a'..'f']) do
        Inc(PosIdx);
    end
    // Case I: Everything else
    else
    begin
      while (PosIdx <= Len) and not (Line[PosIdx] in ['A'..'Z', 'a'..'z', '_', '0'..'9', '$', '#', '''', '{', '(', '/']) do
        Inc(PosIdx);
      if PosIdx = StartIdx then
        Inc(PosIdx); // Advance at least one char or we get an endless loop
    end;
    // Now we draw what we analysed before
    if PosIdx > HScrollFirst + 1 then
    begin
      CharOffset := Max(0, (HScrollFirst + 1) - StartIdx);
      DrawLen := (PosIdx - StartIdx) - CharOffset;
      ScreenX := XStart + ((StartIdx + CharOffset - 1 - HScrollFirst) * FFontSize.cx);

      // Cut on the right if bigger than the screen
      if (StartIdx + CharOffset - 1 - HScrollFirst) + DrawLen > VisCols + 1 then
        DrawLen := (VisCols + 1) - (StartIdx + CharOffset - 1 - HScrollFirst);
      // the actual drawing
      if DrawLen > 0 then
      begin
        StyleToRP(TokenType, RP);
        GfxMove(Rp, ScreenX, YPos);
        GfxText(Rp, PChar(@Line[StartIdx + CharOffset]), DrawLen);
      end;
    end;
  end;

  // Reset Style/Color for next line
  SetSoftStyle(Rp, FS_NORMAL, AskSoftStyle(Rp));
  SetAPen(RP, 1);
  // save state to FLines for next use
  FLines.Objects[LineIdx] := TObject(State);
end;

end.

