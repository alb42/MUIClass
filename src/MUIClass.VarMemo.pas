unit MUIClass.VarMemo;

{$mode ObjFPC}{$H+}

interface

uses
  // Amiga
  mui, intuition, AGraphics, iffparse,
  // FPC
  Classes, SysUtils, Types, Math,
  // MUIClass
  MUIClass.Group, MUIClass.Area, MUIClass.DrawPanel, MUIClass.Gadget,
  MUIClass.Base, MUIClass.Window;

type
  TVMTokenKind = (
    tkNormal,
    tkKeyword,
    tkComment,
    tkDirective,
    tkString,
    tkNumber,
    tkSymbol
  );

  TVMTokenStyle = class
    Pen: LongInt;           // Amiga-Pen
    FontStyle: LongWord;    // FS_NORMAL, FSF_BOLD, FSF_ITALIC, FSF_UNDERLINED
  end;

  TVMAllStyles = array[TVMTokenKind] of TVMTokenStyle;

  { TVMHighlighter }

  TVMHighlighter = class
  private
    FStyles: TVMAllStyles;
  protected
    class function GetName: string; virtual;
  public
    constructor Create; virtual;
    destructor Destroy; override;

    procedure UpdateStates(FLines: TStringList); virtual; abstract;
    procedure DrawHighlightedLine(Rp: PRastPort; FLines: TStringList; LineIdx, HScrollFirst, XStart, YPos, VisCols: Integer; FFontSize: TSize); virtual; abstract;
    procedure SetTokenColor(Style: TVMTokenKind; APen: LongInt; AFontStyle: LongWord); virtual;
    procedure StyleToRP(TokenKind: TVMTokenKind; RP: PRastPort); virtual;
    property Styles: TVMAllStyles read FStyles;
    property Name: string read GetName;
  end;


  TGutterFeature = (gfLineNumbers);
  TGutterFeatures = set of TGutterFeature;
  { TMUIVarMemo }

  TMUIVarMemo = class(TMUIGroup)
  private
    DB: TDrawBuffer;

    FBackgroundPen: Integer;
    FChanged: Boolean;
    // Gutter
    FGutterFeatures: TGutterFeatures;
    FGutterRect: TRect;
    FHighLighter: TVMHighlighter;
    FMarkerPen: Integer;
    FOnChanged: TNotifyEvent;
    FOnCursorMove: TNotifyEvent;
    FTextPen: Integer;

    // Text area Sizes
    FTextRect: Types.TRect;  // Rectangle where the actual text is
    FFontSize: Types.TSize;
    // Cursor Stuff
    FCursor: Types.TPoint;   // Cursorposition in char position
    // Marking
    FSelAnchor: Types.TPoint;
    FSelecting: Boolean;
    // Text Stuff
    FLines: TStringList;
    FBlockChangeEvent: Boolean;
    // GUI parts
    FTextEdit: TMUIDrawPanel;
    FVScroll: TMUIScrollbar;
    FHScroll: TMUIScrollbar;
    // Events
    procedure DrawTextEdit(Sender: TObject; Rp: PRastPort; DrawRect: TRect);
    function GetSelText: string;
    procedure GutterDraw(Rp: PRastPort; var DrawRect: TRect);
    procedure LinesChanged(Sender: TObject);
    procedure ScrollChange(Sender: TObject);
    procedure SetBackgroundPen(AValue: Integer);
    procedure SetChanged(AValue: Boolean);
    procedure SetCursorPos(AValue: TPoint);
    procedure SetGutterFeatures(AValue: TGutterFeatures);
    procedure SetHighlighter(AValue: TVMHighlighter);
    procedure SetMarkerPen(AValue: Integer);
    procedure SetTextPen(AValue: Integer);

    procedure TextKeyDown(Sender: TObject; Shift: TMUIShiftState; Code: Word; Key: Char; var EatEvent: Boolean);
    procedure TextMouseDown(Sender: TObject; MouseBtn: TMUIMouseBtn; X, Y: Integer; var EatEvent: Boolean);
    procedure TextMouseMove(Sender: TObject; X, Y: Integer; var EatEvent: Boolean);
    procedure TextMouseUp(Sender: TObject; MouseBtn: TMUIMouseBtn; X, Y: Integer; var EatEvent: Boolean);
    procedure TextMouseWheel(Sender: TObject; ScrollUp: Boolean; var EatEvent: Boolean);

    // conversation routines
    function CharToPixel(CharPos: TPoint): TPoint;
    function PixelToChar(PixelPos: TPoint): TPoint;
    // Marking routines
    function HasSelection: Boolean;
    procedure GetNormalizedSelection(out StartPos, EndPos: TPoint);
    procedure DeleteSelection;

    procedure DoCursorEvent;

  public
    constructor Create; override;
    destructor Destroy; override;

    procedure Redraw;
    procedure CopyToClip;
    procedure CutToClip;
    procedure PasteFromClip;

    property Lines: TStringList read FLines; // Contents of the memo
    property GutterFeatures: TGutterFeatures read FGutterFeatures write SetGutterFeatures;
    property Highlighter: TVMHighlighter read FHighLighter write SetHighlighter;
    // colors
    property MarkerPen: Integer read FMarkerPen write SetMarkerPen;
    property BackgroundPen: Integer read FBackgroundPen write SetBackgroundPen;
    property TextPen: Integer read FTextPen write SetTextPen;

    property IsChanged: Boolean read FChanged write SetChanged;
    property OnChanged: TNotifyEvent read FOnChanged write FOnChanged;

    property CursorPos: TPoint read FCursor write SetCursorPos;
    property OnCursorMove: TNotifyEvent read FOnCursorMove write FOnCursorMove;

    property SelText: string read GetSelText;
  end;

implementation

const
  ID_FTXT = 1179932756;
  ID_CHRS = 1128813139;

// get text from Clipboard
function GetTextFromClip(ClipUnit: Byte): AnsiString;
var
  Iff: PIffHandle;
  Error: LongInt;
  Cn: PContextNode;
  Buf: PChar;
  Len: Integer;
  Cu: LongInt;
begin
  GetTextFromClip := '';
  Cu := ClipUnit;
  Iff := AllocIff;
  if Assigned(Iff) then
  begin
    Iff^.iff_Stream := NativeUInt(OpenClipboard(Cu));
    if Iff^.iff_Stream<>0 then
    begin
      InitIffAsClip(iff);
      if OpenIff(Iff, IFFF_READ) = 0 then
      begin
        if StopChunk(iff, ID_FTXT, ID_CHRS) = 0 then
        begin
          while True do
          begin
            Error := ParseIff(iff, IFFPARSE_SCAN);
            if (Error <> 0) and (Error <> IFFERR_EOC) then
              Break;
            Cn := CurrentChunk(Iff);
            if not Assigned(Cn) then
            begin
              Continue;
            end;
            Len := Cn^.cn_Size;
            if (Cn^.cn_Type = ID_FTXT) and (Cn^.cn_ID = ID_CHRS) and (Len > 0) then
            begin
              GetMem(Buf, Len + 1);
              FillChar(Buf^, Len + 1, #0);
              ReadChunkBytes(Iff, Buf, Len);
              GetTextFromClip := GetTextFromClip + AnsiString(Buf);
              FreeMem(Buf);
            end;
          end;
        end;
        CloseIff(Iff);
      end;
      CloseClipboard(PClipBoardHandle(iff^.iff_Stream));
    end;
    FreeIFF(Iff);
  end;
end;

function PutTextToClip(ClipUnit: Byte; Text: AnsiString): Boolean;
var
  Iff: PIffHandle;
  TText: AnsiString;
  Len: Integer;
begin
  PutTextToClip := False;
  Iff := AllocIff;
  if Assigned(Iff) then
  begin
    Iff^.iff_Stream := NativeUInt(OpenClipboard(ClipUnit));
    if Iff^.iff_Stream <> 0 then
    begin
      InitIffAsClip(iff);
      if OpenIff(Iff, IFFF_WRITE) = 0 then
      begin
        if PushChunk(iff, ID_FTXT, ID_FORM, IFFSIZE_UNKNOWN) = 0 then
        begin
          if PushChunk(iff, 0, ID_CHRS, IFFSIZE_UNKNOWN) = 0 then
          begin
            Len := Length(Text);
            TText := Text + #0;
            PutTextToClip := WriteChunkBytes(iff, @(TText[1]), Len) = len;
            PopChunk(iff);
          end;
          PopChunk(iff);
        end;
        CloseIff(iff);
      end;
      CloseClipboard(PClipBoardHandle(iff^.iff_Stream));
    end;
    FreeIFF(Iff);
  end;
end;

{ TVMHighlighter }

class function TVMHighlighter.GetName: string;
begin
  Result := 'None';
end;

constructor TVMHighlighter.Create;
var
  Style: TVMTokenKind;
begin
  for Style in TVMTokenKind do
    FStyles[Style] := TVMTokenStyle.Create;
  SetTokenColor(tkNormal,    1, FS_NORMAL);
  SetTokenColor(tkKeyword,   1, FSF_BOLD);
  SetTokenColor(tkComment,   3, FSF_ITALIC);
  SetTokenColor(tkDirective, 3, FSF_BOLD);
  SetTokenColor(tkString,    3, FS_NORMAL);
  SetTokenColor(tkNumber,    3, FS_NORMAL);
  SetTokenColor(tkSymbol,    1, FS_NORMAL);
end;

destructor TVMHighlighter.Destroy;
var
  Style: TVMTokenKind;
begin
  for Style in TVMTokenKind do
    FStyles[Style].Free;
  inherited Destroy;
end;

procedure TVMHighlighter.SetTokenColor(Style: TVMTokenKind; APen: LongInt; AFontStyle: LongWord);
begin
  FStyles[Style].Pen := APen;
  FStyles[Style].FontStyle := AFontStyle;
end;

procedure TVMHighlighter.StyleToRP(TokenKind: TVMTokenKind; RP: PRastPort);
begin
  SetDrMd(RP, JAM1);
  SetAPen(RP, FStyles[TokenKind].Pen);
  SetSoftStyle(RP, FStyles[TokenKind].FontStyle, AskSoftStyle(Rp));
end;

{ TMUIVarMemo }

procedure TMUIVarMemo.DrawTextEdit(Sender: TObject; Rp: PRastPort; DrawRect: TRect);
var
  VisLines, VisCols, MaxLen, YPos, SelX1, SelX2: LongInt;
  i, LineIdx: Integer;
  Txt, VisTxt: String;
  CursorPix: Types.TPoint;
  HasSel: Boolean;
  SelStart, SelEnd, SelPix: TPoint;
  LocalRP: pRastPort;
  LocalDrawRect: TRect;
begin
  FBlockChangeEvent := True;
  try
    if (DrawRect.Width  <= 0) or (DrawRect.Height <= 0) then
      Exit;

    if not Assigned(DB) or ((DB.Width <> DrawRect.Width) or (DB.Height <> DrawRect.Height) or (DB.RP^.BitMap^.Depth <> RP^.BitMap^.Depth)) then
    begin
      DB.Free;
      DB := TDrawBuffer.Create(DrawRect.Width, DrawRect.Height, RP^.BitMap^.Depth, RP^.BitMap);
      SetFont(DB.RP, RP^.Font);
    end;
    LocalDrawRect := DrawRect;
    LocalDrawRect.SetLocation(0,0);
    LocalRP := DB.RP;

    SetRast(LocalRp, FBackgroundPen);

    FFontSize.cx := Rp^.TxWidth;
    FFontSize.cy := Rp^.TxHeight;
    if (FFontSize.cx <= 0) or (FFontSize.cy <= 0) then
      Exit;

    // Draw Gutter, attention changes LocalDrawRect if gutter is active
    GutterDraw(LocalRP, LocalDrawRect);

    FTextRect := LocalDrawRect;
    FTextRect.Left := FTextRect.Left + 2; // make some space to the border

    // 1. caluculate the visible rows and columns
    VisLines := FTextRect.Height div FFontSize.cy;
    VisCols := (FTextRect.Width - 4) div FFontSize.cx;

    // Longest line (for FHScroll.Entries)
    MaxLen := 0;
    for i := 0 to FLines.Count - 1 do
      if Length(FLines[i]) > MaxLen then
        MaxLen := Length(FLines[i]);

    // 2. update both Scrollbars
    FVScroll.Entries := FLines.Count;
    FVScroll.Visible := VisLines;

    FHScroll.Entries := MaxLen + 1; // +1 Space for the cursor
    FHScroll.Visible := VisCols;

    // 3. Draw Cursor (only when in the visible area)
    if InRange(FCursor.Y, FVScroll.First, FVScroll.First + VisLines - 1) and
       InRange(FCursor.X, FHScroll.First, FHScroll.First + VisCols - 1) then
    begin
      CursorPix := CharToPixel(FCursor);

      SetAPen(LocalRp, FTextPen);
      // Cursor as Line
      gfxMove(LocalRP, CursorPix.X - 1, CursorPix.Y);
      Draw(LocalRP, CursorPix.X - 1, CursorPix.Y + FFontSize.cy - 1);
    end;

    // Selection
    HasSel := HasSelection;
    if HasSel then
      GetNormalizedSelection(SelStart, SelEnd);

    // 4. draw visible area
    SetDrMd(LocalRp, JAM1);
    YPos := FTextRect.Top + LocalRp^.TxBaseline;

    for i := 0 to VisLines do
    begin
      SetAPen(LocalRp, FTextPen);

      LineIdx := FVScroll.First + i;
      if LineIdx >= FLines.Count then
        Break;

      Txt := FLines[LineIdx];

      if HasSel and InRange(LineIdx, SelStart.Y, SelEnd.Y) then
      begin
        // Start- und Endcolumn in this line
        if LineIdx = SelStart.Y then SelX1 := SelStart.X else SelX1 := 0;
        if LineIdx = SelEnd.Y then SelX2 := SelEnd.X else SelX2 := Length(Txt) + 1;

        // Cut to the visble area
        SelX1 := Max(SelX1, FHScroll.First);
        SelX2 := Min(SelX2, FHScroll.First + VisCols + 1);

        if SelX2 > SelX1 then
        begin
          SelPix := CharToPixel(Point(SelX1, LineIdx));
          SetAPen(LocalRp, FMarkerPen); // marker color (z.B. Amiga-Blue)
          RectFill(LocalRp, SelPix.X, SelPix.Y, SelPix.X + ((SelX2 - SelX1) * FFontSize.cx) - 1, SelPix.Y + FFontSize.cy - 1);
          SetAPen(LocalRP, FTextPen);
        end;
      end;


      // cut text from FHScroll.First
      if Length(Txt) > FHScroll.First then
      begin
        SetDrMd(LocalRP, JAM1);
        if Assigned(FHighLighter) then
        begin
          FHighLighter.DrawHighlightedLine(LocalRP, FLines, LineIdx, FHScroll.First, FTextRect.Left, YPos, VisCols, FFontSize);
        end
        else
        begin
          VisTxt := Copy(Txt, FHScroll.First + 1, VisCols + 1); // one basiert... thats why +1
          GfxMove(LocalRp, FTextRect.Left, YPos);
          GfxText(LocalRp, PChar(VisTxt), Length(VisTxt));
        end;
      end;

      Inc(YPos, FFontSize.cy);
    end;

    DB.DrawToRastPort(DrawRect.Left, DrawRect.Top, RP);
  finally
    FBlockChangeEvent := False;
  end;
end;

function TMUIVarMemo.GetSelText: string;
var
  S, E: TPoint;
  i: Integer;
begin
  Result := '';
  if not HasSelection then
    Exit;

  GetNormalizedSelection(S, E);

  if S.Y = E.Y then
  begin
    // Selection is on a single line (1-based Copy vs 0-based X)
    Result := Copy(FLines[S.Y], S.X + 1, E.X - S.X);
  end
  else
  begin
    // Selection spans multiple lines
    // 1. Remainder of the first selected line
    Result := System.Copy(FLines[S.Y], S.X + 1, MaxInt) + LineEnding;

    // 2. All full lines in between
    for i := S.Y + 1 to E.Y - 1 do
      Result := Result + FLines[i] + LineEnding;

    // 3. Beginning of the last selected line
    Result := Result + System.Copy(FLines[E.Y], 1, E.X);
  end;
end;


procedure TMUIVarMemo.GutterDraw(Rp: PRastPort; var DrawRect: TRect);
var
  MaxLength, TextW: SizeInt;
  YPos, VisLines: LongInt;
  i, LineIdx, LineNum: Integer;
  NumStr: String;
begin
  FGutterRect := TRect.Empty;
  //
  if FGutterFeatures = [] then
    Exit;

  // check all features and calculate the size of gutter
  if gfLineNumbers in FGutterFeatures then
  begin
    MaxLength := Length(IntToStr(FLines.Count)) + 1;

    FGutterRect := DrawRect;
    FGutterRect.Width := MaxLength * FFontSize.cx;
    DrawRect.Left := FGutterRect.Right;
  end;

  // Draw Gutter Background
  if not FGutterRect.IsEmpty then
  begin
     // 1. Gutter-background & divider line
    SetAPen(Rp, 0); // background color (z.B. Amiga-Grey = 0)
    RectFill(Rp, FGutterRect.Left, FGutterRect.Top, FGutterRect.Right - 1, FGutterRect.Bottom);

    SetAPen(Rp, 1); // divider line oin the right
    GfxMove(Rp, FGutterRect.Right - 1, FGutterRect.Top);
    Draw(Rp, FGutterRect.Right - 1, FGutterRect.Bottom);
  end;


  // Draw Line numbers
  if gfLineNumbers in FGutterFeatures then
  begin
    SetDrMd(Rp, JAM1);
    YPos := FGutterRect.Top + Rp^.TxBaseline;

    VisLines := DrawRect.Height div FFontSize.cy;

    SetDrMd(RP, JAM1);
    SetAPen(RP, 1);
    for i := 0 to VisLines do
    begin
      LineIdx := FVScroll.First + i;
      if LineIdx >= FLines.Count then
        Break;

      LineNum := LineIdx + 1; //
      if (LineNum = 1) or ((LineNum mod 5) = 0) or (LineNum - 1 = FCursor.Y) then
        NumStr := IntToStr(LineNum)
      else
        NumStr := '.';

      // draw number right aligned
      TextW := Length(NumStr) * FFontSize.cx;
      GfxMove(Rp, FGutterRect.Right - 4 - TextW, YPos);
      GfxText(Rp, PChar(NumStr), Length(NumStr));
      Inc(YPos, FFontSize.cy);
    end;
  end;
end;

procedure TMUIVarMemo.LinesChanged(Sender: TObject);
begin
  if FBlockChangeEvent then
    Exit;
  if FLines.Count = 0 then
    FLines.Add('');

  if FCursor.Y >= FLines.Count then
    FCursor.Y := FLines.Count - 1;
  if FCursor.X > Length(FLines[FCursor.Y]) then
    FCursor.X := Length(FLines[FCursor.Y]);

  if Assigned(FHighLighter) then
  begin
    FBlockChangeEvent := True;
    try
      FHighLighter.UpdateStates(FLines);
    finally
      FBlockChangeEvent := False;
    end;
  end;

  FTextEdit.RedrawObject;
  IsChanged := True;
end;

procedure TMUIVarMemo.ScrollChange(Sender: TObject);
begin
  FTextEdit.RedrawObject;
end;

procedure TMUIVarMemo.SetBackgroundPen(AValue: Integer);
begin
  if FBackgroundPen = AValue then
  Exit;
  FBackgroundPen := AValue;
  FTextEdit.RedrawObject;
end;

procedure TMUIVarMemo.SetChanged(AValue: Boolean);
begin
  if FChanged = AValue then
    Exit;
  FChanged := AValue;
  if Assigned(FOnChanged) then
    FOnChanged(Self);
end;

procedure TMUIVarMemo.SetCursorPos(AValue: TPoint);
begin
  if FCursor = AValue then
    Exit;
  FCursor := AValue;
  //
  if FCursor.Y >= FLines.Count then
    FCursor.Y := FLines.Count - 1;
  if FCursor.X > Length(FLines[FCursor.Y]) then
    FCursor.X := Length(FLines[FCursor.Y]);
  FTextEdit.RedrawObject;
  DoCursorEvent;
end;

procedure TMUIVarMemo.SetGutterFeatures(AValue: TGutterFeatures);
begin
  if FGutterFeatures = AValue then
    Exit;
  FGutterFeatures := AValue;
  FTextEdit.RedrawObject;
end;

procedure TMUIVarMemo.SetHighlighter(AValue: TVMHighlighter);
begin
  if FHighLighter = AValue then
    Exit;
  FHighLighter := AValue;
  if Assigned(FHighLighter) then
  begin
    FBlockChangeEvent := True;
    try
      FHighLighter.UpdateStates(FLines);
    finally
      FBlockChangeEvent := False;
    end;
  end;
  FTextEdit.RedrawObject;
end;

procedure TMUIVarMemo.SetMarkerPen(AValue: Integer);
begin
  if FMarkerPen = AValue then
    Exit;
  FMarkerPen := AValue;
  FTextEdit.RedrawObject;
end;

procedure TMUIVarMemo.SetTextPen(AValue: Integer);
begin
  if FTextPen = AValue then
    Exit;
  FTextPen := AValue;
  FTextEdit.RedrawObject;
end;

procedure TMUIVarMemo.TextKeyDown(Sender: TObject; Shift: TMUIShiftState; Code: Word; Key: Char; var EatEvent: Boolean);
var
  Line, s: string;
  HadSelection: Boolean;
  SP, EP: TPoint;
  i: LongInt;
  NumRemoved: Integer;
begin
  EatEvent := True;

  if (mssRAmiga in Shift) or (mssCtrl in Shift) then
  begin
    case UpCase(Key) of
      'C': begin
        CopyToClip;
        Exit;
      end;
      'X': begin
        CutToClip;
        Exit;
      end;
      'V': begin
        PasteFromClip;
        Exit;
      end;
    end;
  end;

  // 1. Special KEy (via RawKey-Codes)
  case Code of
    CURSORUP: begin // Cursor up
      if FCursor.Y > 0 then
      begin
        Dec(FCursor.Y);
        FCursor.X := EnsureRange(FCursor.X, 0, Length(FLines[FCursor.Y]));
        if not (mssShift in Shift) then
          FSelAnchor := FCursor;
      end;
    end;
    CURSORDOWN: begin // Cursor down
      if FCursor.Y < FLines.Count - 1 then
      begin
        Inc(FCursor.Y);
        FCursor.X := EnsureRange(FCursor.X, 0, Length(FLines[FCursor.Y]));
        if not (mssShift in Shift) then
          FSelAnchor := FCursor;
      end;
    end;
    CURSORLEFT: begin // Cursor left
      if FCursor.X > 0 then
      begin
        Dec(FCursor.X);
        if not (mssShift in Shift) then
          FSelAnchor := FCursor;
      end;
    end;
    CURSORRIGHT: begin // Cursor right
      if FCursor.X < Length(FLines[FCursor.Y]) then
      begin
        Inc(FCursor.X);
        if not (mssShift in Shift) then
          FSelAnchor := FCursor;
      end;
    end;
    $42: begin  // Shift + TAB decrease intend
      GetNormalizedSelection(SP, EP);
      if SP.Y < EP.Y then
      begin
        if mssShift in Shift then
        begin
          FLines.BeginUpdate;
          try
            for i := SP.Y to EP.Y do
            begin
              NumRemoved := 0;
              s := FLines[i];
              if Length(s) >= 1 then
                if s[1] = ' ' then
                begin
                  Inc(NumRemoved);
                  Delete(s, 1, 1);
                end;
              if Length(s) >= 1 then
                if s[1] = ' ' then
                begin
                  Inc(NumRemoved);
                  Delete(s, 1, 1);
                end;
              FLines[i] := s;
              if i = FSelAnchor.Y then
                FSelAnchor.X := FSelAnchor.X - NumRemoved;
              if i = FCursor.Y then
                FCursor.X := FCursor.X - NumRemoved;
            end;
            SP.X := SP.X + 2;
            EP.X := EP.X + 2;
          finally
            FLines.EndUpdate;
          end;
        end;
      end;
    end;
  end;

  // 2. printable characters and control chars (VanillaKey / Key)
  HadSelection := HasSelection;  // remembner if we had a selection at this point
  if key in [#8, #13, #32..#127, #160..#255] then
    DeleteSelection; // input deletes selection
  Line := FLines[FCursor.Y];
  case Key of
    #8: begin // Backspace
      if not HadSelection then // ignore backspace when there was a selection -> or it deletes one more
      begin
        if FCursor.X > 0 then
        begin
          Delete(Line, FCursor.X, 1);
          Dec(FCursor.X);
          FLines[FCursor.Y] := Line;
        end
        else if FCursor.Y > 0 then
        begin
          // join line with the line before
          Dec(FCursor.Y);
          FCursor.X := Length(FLines[FCursor.Y]);
          FLines[FCursor.Y] := FLines[FCursor.Y] + Line;
          FLines.Delete(FCursor.Y + 1);
        end;
        FSelAnchor := FCursor;
      end;
    end;
    #127: begin // Delete
      if not HadSelection then
      begin
        if FCursor.X < Length(Line) then
        begin
          Delete(Line, FCursor.X + 1, 1);
          FLines[FCursor.Y] := Line;
          FSelAnchor := FCursor;
        end
        else if FCursor.Y < FLines.Count - 1 then
        begin
          // at line end join with next line
          FLines[FCursor.Y] := Line + FLines[FCursor.Y + 1];
          FLines.Delete(FCursor.Y + 1);
          FSelAnchor := FCursor;
        end;
      end;
    end;
    #13: begin // Enter / Return
      FLines.Insert(FCursor.Y + 1, Copy(Line, FCursor.X + 1, MaxInt));
      FLines[FCursor.Y] := Copy(Line, 1, FCursor.X);
      Inc(FCursor.Y);
      FCursor.X := 0;
      FSelAnchor := FCursor;
    end;
    #9: begin // increase intend
      GetNormalizedSelection(SP, EP);
      if SP.Y < EP.Y then
      begin
        FLines.BeginUpdate;
        try
          for i := SP.Y to EP.Y do
            FLines[i] := '  ' + FLines[i];
          SP.X := SP.X + 2;
          EP.X := EP.X + 2;
          FSelAnchor.X := FSelAnchor.X + 2;
          FCursor.X := FCursor.X + 2;
        finally
          FLines.EndUpdate;
        end;
      end
      else
      begin
        Insert(Key, Line, FCursor.X + 1);
        FLines[FCursor.Y] := Line;
        Inc(FCursor.X);
        FSelAnchor := FCursor;
      end;
    end;
    #32..#126, #160..#255: begin // Normal chars
      Insert(Key, Line, FCursor.X + 1);
      FLines[FCursor.Y] := Line;
      Inc(FCursor.X);
      FSelAnchor := FCursor;
    end;
  else
    if Code = 0 then
      EatEvent := False;
  end;

    // Vertical Auto-Scroll
  if FCursor.Y < FVScroll.First then
    FVScroll.First := FCursor.Y
  else if FCursor.Y >= FVScroll.First + FVScroll.Visible then
    FVScroll.First := FCursor.Y - FVScroll.Visible + 1;

  // Horizontal Auto-Scroll
  if FCursor.X < FHScroll.First then
    FHScroll.First := FCursor.X
  else if FCursor.X >= FHScroll.First + FHScroll.Visible then
    FHScroll.First := FCursor.X - FHScroll.Visible + 1;

  DoCursorEvent;

  FTextEdit.RedrawObject;
end;


procedure TMUIVarMemo.TextMouseDown(Sender: TObject; MouseBtn: TMUIMouseBtn; X, Y: Integer; var EatEvent: Boolean);
var
  P: TMUIWithParent;
begin
  if MouseBtn <> mmbLeft then
    Exit;
  P := Self;
  while Assigned(P) and not (P is TMUIWindow) do
  begin
    if P.Parent is TMUIWithParent then
      P := TMUIWithParent(P.Parent)
    else
      Break;
  end;

  if Assigned(P) and (P is TMUIWindow) then
    TMUIWindow(P).ActiveObject := FTextEdit;

  EatEvent := True;

  // 3. calculate cursor position from mouse position
  if FLines.Count > 0 then
  begin
    FCursor := PixelToChar(Point(x, y));
    FCursor.Y := EnsureRange(FCursor.Y, 0, FLines.Count - 1);
    FCursor.X := EnsureRange(FCursor.X, 0, Length(FLines[FCursor.Y]));
    FSelAnchor := FCursor;
    FSelecting := True;
    FTextEdit.RedrawObject;
    DoCursorEvent;
  end;
end;

function TMUIVarMemo.CharToPixel(CharPos: TPoint): TPoint;
begin
  Result := Point(-1, -1); //illegal pixel position
  if (FFontSize.cx <= 0) or (FFontSize.cy <= 0) then
    Exit;
  Result.X := FTextRect.Left + ((CharPos.X - FHScroll.First) * FFontSize.cx);
  Result.Y := FTextRect.Top + ((CharPos.Y - FVScroll.First) * FFontSize.cy);
end;

function TMUIVarMemo.PixelToChar(PixelPos: TPoint): TPoint;
begin
  Result := Point(-1, -1); //illegal char position
  if (FFontSize.cx <= 0) or (FFontSize.cy <= 0) then
    Exit;
  Result.X := FHScroll.First + (Max(0, PixelPos.X - FGutterRect.Width - 2) div FFontSize.cx);
  Result.Y := FVScroll.First + (Max(0, PixelPos.Y) div FFontSize.cy);
end;

function TMUIVarMemo.HasSelection: Boolean;
begin
  Result := (FSelAnchor.X <> FCursor.X) or (FSelAnchor.Y <> FCursor.Y);
end;

procedure TMUIVarMemo.GetNormalizedSelection(out StartPos, EndPos: TPoint);
begin
  if (FSelAnchor.Y < FCursor.Y) or ((FSelAnchor.Y = FCursor.Y) and (FSelAnchor.X <= FCursor.X)) then
  begin
    StartPos := FSelAnchor;
    EndPos := FCursor;
  end
  else
  begin
    StartPos := FCursor;
    EndPos := FSelAnchor;
  end;
end;

procedure TMUIVarMemo.DeleteSelection;
var
  S, E: TPoint;
  i: Integer;
begin
  if not HasSelection then
    Exit;

  GetNormalizedSelection(S, E);

  if S.Y = E.Y then
  begin
    // Selection in one line
    FLines[S.Y] := Copy(FLines[S.Y], 1, S.X) + Copy(FLines[S.Y], E.X + 1, MaxInt);
  end
  else
  begin
    // Multi line selection delete, join lines
    FLines[S.Y] := Copy(FLines[S.Y], 1, S.X) + Copy(FLines[E.Y], E.X + 1, MaxInt);
    for i := E.Y downto S.Y + 1 do
      FLines.Delete(i);
  end;

  FCursor := S;
  FSelAnchor := FCursor;
end;

procedure TMUIVarMemo.DoCursorEvent;
begin
  if Assigned(FOnCursorMove) then
    FOnCursorMove(Self);
end;

procedure TMUIVarMemo.TextMouseWheel(Sender: TObject; ScrollUp: Boolean; var EatEvent: Boolean);
begin
  EatEvent := True;
  if ScrollUp then
    FVScroll.First := Max(0, FVScroll.First - 3)
  else
    FVScroll.First := Min(FVScroll.Entries, FVScroll.First + 3)
end;

procedure TMUIVarMemo.TextMouseMove(Sender: TObject; X, Y: Integer; var EatEvent: Boolean);
begin
  if FSelecting and (FLines.Count > 0) then
  begin
    FCursor := PixelToChar(Point(x, y));
    FCursor.Y := EnsureRange(FCursor.Y, 0, FLines.Count - 1);
    FCursor.X := EnsureRange(FCursor.X, 0, Length(FLines[FCursor.Y]));
    FTextEdit.RedrawObject;
    EatEvent := True;
  end;
end;

procedure TMUIVarMemo.TextMouseUp(Sender: TObject; MouseBtn: TMUIMouseBtn; X, Y: Integer; var EatEvent: Boolean);
begin
  if MouseBtn = mmbLeft then
  begin
    Unused(X);
    Unused(Y);
    EatEvent := True;
    FSelecting := False;
    DoCursorEvent;
  end;
end;

constructor TMUIVarMemo.Create;
begin
  inherited Create;
  // Inits
  DB := nil;
  FSelecting := False;
  FCursor := Point(0, 0);
  FSelAnchor := FCursor;
  FHighLighter := nil;
  FBlockChangeEvent := False;
  // color pens
  FTextPen := 1; // standard Amiga 1 = Black
  FBackgroundPen := 2; // standard Amiga 2 = White
  FMarkerPen := 3; // standard Amiga 3 = blue


  FLines := TStringList.Create;
  FLines.Add('');
  FLines.OnChange  := @LinesChanged;

  Horiz := False;
  Columns := 2;
  HorizSpacing := 0;
  VertSpacing := 0;
  CycleChain := 1;

  FTextEdit := TMUIDrawPanel.Create;
  FTextEdit.Font := MUIV_Font_Fixed;
  //FTextEdit.CycleChain := 1;
  FTextEdit.FillArea := False;
  FTextEdit.OnDrawObject  := @DrawTextEdit;
  FTextEdit.OnMouseDown  := @TextMouseDown;
  FTextEdit.OnKeyDown  := @TextKeyDown;
  FTextEdit.OnMouseMove  := @TextMouseMove;
  FTextEdit.OnMouseUp   := @TextMouseUp;
  FTextEdit.OnMouseWheel := @TextMouseWheel;
  FTextEdit.Parent := Self;

  FVScroll := TMUIScrollbar.Create;
  FVScroll.Frame := MUIV_Frame_None;
  FVScroll.Horiz := False;
  FVScroll.OnFirstChange  := @ScrollChange;
  FVScroll.Parent := Self;

  FHScroll := TMUIScrollbar.Create;
  FHScroll.Frame := MUIV_Frame_None;
  FHScroll.Horiz := True;
  FHScroll.OnFirstChange := @ScrollChange;
  FHScroll.Parent := Self;

  TMUIRectangle.Create.Parent := Self;

end;

destructor TMUIVarMemo.Destroy;
begin
  FLines.Free;
  FHighLighter.Free;
  DB.Free;
  inherited Destroy;
end;

procedure TMUIVarMemo.Redraw;
begin
  FTextEdit.RedrawObject;
end;

procedure TMUIVarMemo.CopyToClip;
begin
  if HasSelection then
    PutTextToClip(0, GetSelText);
end;

procedure TMUIVarMemo.CutToClip;
begin
  if HasSelection then
  begin
    PutTextToClip(0, GetSelText);
    DeleteSelection;
    DoCursorEvent;
    FTextEdit.RedrawObject;
  end;
end;

procedure TMUIVarMemo.PasteFromClip;
var
  ClipText, Prefix, Suffix: AnsiString;
  PasteLines: TStringList;
  i: Integer;
begin
  ClipText := GetTextFromClip(0);
  if ClipText = '' then
    Exit;

  // if there is a selection, delete it
  if HasSelection then
    DeleteSelection;

  // make all #10 as line ending
  ClipText := StringReplace(ClipText, #13#10, #10, [rfReplaceAll]);
  ClipText := StringReplace(ClipText, #13, #10, [rfReplaceAll]);

  PasteLines := TStringList.Create;
  try
    PasteLines.Text := ClipText;
    // Falls ClipText nur aus einem Zeilenumbruch bestand, fügt TStringList.Text
    // manchmal eine leere Zeile hinzu – wir stellen sicher, dass mindestens 1 Eintrag existiert:
    if PasteLines.Count = 0 then
      PasteLines.Add('');

    // Text vor und nach dem Cursor in der aktuellen Zeile sichern
    Prefix := Copy(FLines[FCursor.Y], 1, FCursor.X);
    Suffix := Copy(FLines[FCursor.Y], FCursor.X + 1, MaxInt);

    FLines.BeginUpdate;
    try
      if PasteLines.Count = 1 then
      begin
        // insert a single line
        FLines[FCursor.Y] := Prefix + PasteLines[0] + Suffix;
        Inc(FCursor.X, Length(PasteLines[0]));
      end
      else
      begin
        // insert multiple line
        // 1. line, append to the exisitng line
        FLines[FCursor.Y] := Prefix + PasteLines[0];

        // 2. add complete lines
        for i := 1 to PasteLines.Count - 2 do
          FLines.Insert(FCursor.Y + i, PasteLines[i]);

        // 3. last line with suffix Zeile
        FLines.Insert(FCursor.Y + PasteLines.Count - 1, PasteLines[PasteLines.Count - 1] + Suffix);

        // Cursor ans Ende des eingefügten Blocks setzen
        Inc(FCursor.Y, PasteLines.Count - 1);
        FCursor.X := Length(PasteLines[PasteLines.Count - 1]);
      end;
    finally
      FLines.EndUpdate;
    end;

    // Auswahlanker auf die neue Cursor-Position setzen
    FSelAnchor := FCursor;

    // Auto-Scroll anpassen (analog zu TextKeyDown)
    if FCursor.Y < FVScroll.First then
      FVScroll.First := FCursor.Y
    else if FCursor.Y >= FVScroll.First + FVScroll.Visible then
      FVScroll.First := FCursor.Y - FVScroll.Visible + 1;

    if FCursor.X < FHScroll.First then
      FHScroll.First := FCursor.X
    else if FCursor.X >= FHScroll.First + FHScroll.Visible then
      FHScroll.First := FCursor.X - FHScroll.Visible + 1;

    DoCursorEvent;
    FTextEdit.RedrawObject;
  finally
    PasteLines.Free;
  end;
end;

end.

