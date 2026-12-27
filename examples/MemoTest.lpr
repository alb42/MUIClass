program MemoTest;
{$mode Objfpc}{$H+}
uses
  AGraphics, intuition, MUI, Utility, fgl, muihelper,
  SysUtils,
  MUIClass.Base, MUIClass.Window, MUIClass.Menu, MUIClass.Dialog,
  MUIClass.VarMemo, MUIClass.Highlighter.Pascal;

type
  THighColors = record
    TokenKind: TVMTokenKind;
    R,G,B: Byte;
    Style: LongWord;
  end;

  { TMyWindow }

  TMyWindow = class(TMUIWindow)
  private
    Memo: TMUIVarMemo; // the memo iteself
    FFilename: string;
    FAllPens: specialize TFPGList<Integer>;  // list of all pens we use
    procedure CloseEvent(Sender: TObject; var CloseAction: TCloseAction);
    procedure NewEvent(Sender: TObject);
    procedure OpenEvent(Sender: TObject);
    procedure QuitEvent(Sender: TObject);
    procedure SaveAsEvent(Sender: TObject);
    procedure SaveEvent(Sender: TObject);
    procedure ShowEvent(Sender: TObject);
  public
    constructor Create; override;
    destructor Destroy; override;
  end;

const
  // list of token colors/style, all other stay default
  HighColors: array of THighColors = (
    (TokenKind: tkComment;   R: $00; G: $80; B:$00; Style: FS_NORMAL),
    (TokenKind: tkNumber;    R: $80; G: $00; B:$80; Style: FS_NORMAL),
    (TokenKind: tkKeyword;   R: $00; G: $00; B:$80; Style: FSF_BOLD),
    (TokenKind: tkString;    R: $80; G: $00; B:$80; Style: FS_NORMAL),
    (TokenKind: tkDirective; R: $FF; G: $60; B:$60; Style: FS_NORMAL)
  );

{ TMyWindow }

procedure TMyWindow.ShowEvent(Sender: TObject);
var
  Scr: PScreen;
  i: Integer;
  Pen: LongInt;
begin
  // try to get the colors and set the style (only if we got a color)
  Scr := Self.Screen;
  if Assigned(Scr) then
  begin
    for i := 0 to High(HighColors) do
    begin
      Pen := ObtainBestPen(Scr^.ViewPort.ColorMap, HighColors[i].R * $01010101, HighColors[i].G * $01010101, HighColors[i].B * $01010101, [TAG_END]);
      if Pen >= 0 then
      begin
        Memo.Highlighter.SetTokenColor(HighColors[i].TokenKind, Pen, HighColors[i].Style);
        FAllPens.Add(Pen);
      end;
    end;
  end;

  if (ParamCount > 0) and FileExists(ParamStr(1)) then
  try
    FFilename := ParamStr(1);
    Memo.Lines.LoadFromFile(FFilename);
    Title := ExtractFilename(FFilename);
  except
    ;
  end;
  Memo.Redraw; // force memo to redraw
end;

procedure TMyWindow.CloseEvent(Sender: TObject; var CloseAction: TCloseAction);
var
  Scr: intuition.PScreen;
  i: Integer;
begin
  // free all the pens before we close the window
  Scr := Self.Screen;
  if Assigned(Scr) then
  begin
    for i := 0 to FAllPens.Count - 1 do
      ReleasePen(Scr^.ViewPort.ColorMap, FAllPens[i]);
    FAllPens.Clear;
  end;
end;

procedure TMyWindow.NewEvent(Sender: TObject);
begin
  Memo.Lines.Clear;
  FFilename := '';
  Title := '<NewFile>';
end;

procedure TMyWindow.OpenEvent(Sender: TObject);
var
  OpenDialog: TFileDialog;
begin
  OpenDialog := TFileDialog.Create;
  try
    if OpenDialog.Execute and FileExists(OpenDialog.FileName) then
    begin
      FFilename := OpenDialog.FileName;
      Memo.Lines.LoadFromFile(FFilename);
      Title := ExtractFilename(FFilename);
    end;

  finally
    OpenDialog.Free;
  end;
end;

procedure TMyWindow.QuitEvent(Sender: TObject);
begin
  Self.Close;
end;

procedure TMyWindow.SaveAsEvent(Sender: TObject);
var
  SaveDialog: TFileDialog;
begin
  SaveDialog := TFileDialog.Create;
  try
    SaveDialog.FileName := FFilename;
    SaveDialog.SaveMode := True;
    if SaveDialog.Execute then
    begin
      Memo.Lines.SaveToFile(SaveDialog.FileName);
      FFilename := SaveDialog.FileName;
      Title := ExtractFilename(FFilename);
    end;
  finally
    SaveDialog.Free;
  end;
end;

procedure TMyWindow.SaveEvent(Sender: TObject);
begin
  if FFilename <> '' then
    Memo.lines.SaveToFile(FFilename)
  else
    SaveAsEvent(Sender);
end;

constructor TMyWindow.Create;
var
  Menu: TMUIMenu;
  MI: TMUIMenuItem;
begin
  inherited Create;
  FAllPens := specialize TFPGList<Integer>.Create;

  Title := '<No File loaded>';

  ID := MAKE_ID('M','e','m', 'o');

  OnShow  := @ShowEvent;
  OnCloseRequest  := @CloseEvent;

  Memo := TMUIVarMemo.Create;
  Memo.GutterFeatures := [gfLineNumbers];
  Memo.Highlighter := TVMHighPascal.Create;
  Memo.Parent := Self;

  Self.Menustrip := TMUIMenustrip.Create;

  Menu := TMUIMenu.Create;
  Menu.Title := 'File';
  Menu.Parent := MenuStrip;

  MI := TMUIMenuItem.Create;
  MI.Title := 'New';
  MI.OnTrigger  := @NewEvent;
  MI.ShortCut := 'N';
  MI.Parent := Menu;


  MI := TMUIMenuItem.Create;
  MI.Title := 'Open';
  MI.OnTrigger  := @OpenEvent;
  MI.ShortCut := 'O';
  MI.Parent := Menu;

  MI := TMUIMenuItem.Create;
  MI.Title := 'Save';
  MI.ShortCut := 'S';
  MI.OnTrigger  := @SaveEvent;
  MI.Parent := Menu;

  MI := TMUIMenuItem.Create;
  MI.Title := 'Save As';
  MI.ShortCut := 'A';
  MI.OnTrigger  := @SaveAsEvent;
  MI.Parent := Menu;

  MI := TMUIMenuItem.Create;
  MI.Title := 'Quit';
  MI.ShortCut := 'Q';
  MI.OnTrigger  := @QuitEvent;
  MI.Parent := Menu;
end;

destructor TMyWindow.Destroy;
begin
  FAllPens.Free;
  inherited Destroy;
end;


begin
  TMyWindow.Create;

  MUIApp.Run;
end.

