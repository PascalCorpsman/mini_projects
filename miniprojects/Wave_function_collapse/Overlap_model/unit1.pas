(******************************************************************************)
(* Wave function collapse (Ovelap mode)                            23.01.2024 *)
(*                                                                            *)
(* Version     : 0.06                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Demonstration application of Wave function collapse algorithm*)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* Known Issues: none                                                         *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*               0.02 - Cleanup                                               *)
(*                      Floor feature                                         *)
(*                      Improve gui                                           *)
(*               0.03 - allow wrap                                            *)
(*               0.04 - ADD: Constraint Editor                                *)
(*               0.05 - Show pattern infos                                    *)
(*               0.06 - FIX: left right was swapped                           *)
(*                                                                            *)
(******************************************************************************)
(*
 * This started as FPC port of https://github.com/D-T-666/wave-function-collapse-p5
 *)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  ExtDlgs, uwfc;

Const
  Refreshrate = 100;

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    Button7: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    CheckBox3: TCheckBox;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Image1: TImage;
    Image2: TImage;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    OpenPictureDialog1: TOpenPictureDialog;
    SaveDialog1: TSaveDialog;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Button7Click(Sender: TObject);
    Procedure CheckBox1Click(Sender: TObject);
    Procedure CheckBox2Click(Sender: TObject);
    Procedure CheckBox3Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
  private
    wfc: TWFC;
    lt: Int64;
    Pattern: TBitmap;
    Running: Boolean; // True, while wfc.run is active
    CloseAfterRun: Boolean;
    Procedure SetRunning(Value: Boolean);
    Procedure OnUpdatedStep(Sender: TObject; Const Info: TInfo);
    Procedure LoadPattern(Const Filename: String);
  public

  End;

Var
  Form1: TForm1;

(*
 * Loads .bmp and .png files, Nil if not possible (the user is already informed then)
 *)
Function LoadImageFile(Const Filename: String): TBitmap;

Implementation

{$R *.lfm}

Uses unit2, uhelper;

(*
 * Formatiert TimeInmS als möglich hübsche Zeiteinheit
 *
 * 0ms bis x Tage [ Jahre werden nicht unterstützt da sonst schaltjahre und ettliches mehr berücksichtigt werden müssen
 * 0 => 0ms
 * 500 => 500ms
 * 1000 => 1s
 * 1500 => 1,5s
 * 65000 => 1:05min
 * 80000 => 1:20min
 * 3541000 => 59:01min
 * 3600000 => 1h
 * 3660000 => 1:01h
 * 86400000 => 1d
 * 129600000 => 1d 12h
 * 30762000000 => 356d 1h
 *)

Function PrettyTime(Time_in_ms: UInt64): String;
Var
  hs, digits, sts, sep, s: String;
  st, i: integer;
  b: Boolean;
Begin
  s := 'ms';
  hs := '';
  sep := DefaultFormatSettings.DecimalSeparator;
  st := 0;
  b := false;
  digits := '3';
  // [0 .. 60[ s
  If Time_in_ms >= 1000 Then Begin
    st := Time_in_ms Mod 1000;
    Time_in_ms := Time_in_ms Div 1000;
    s := 's';
    b := true;
  End;
  // [1 .. 60[ min
  If (Time_in_ms >= 60) And b Then Begin
    st := Time_in_ms Mod 60;
    Time_in_ms := Time_in_ms Div 60;
    s := 'min';
    sep := DefaultFormatSettings.TimeSeparator;
    digits := '2';
  End
  Else
    b := false;
  // [1 .. 24[ h
  If (Time_in_ms >= 60) And b Then Begin
    st := Time_in_ms Mod 60;
    Time_in_ms := Time_in_ms Div 60;
    s := 'h';
  End
  Else
    b := false;
  // [1 ..  d
  If (Time_in_ms >= 24) And b Then Begin
    st := Time_in_ms Mod 24;
    Time_in_ms := Time_in_ms Div 24;
    hs := 'd';
    If st <> 0 Then s := 'h';
    sep := ' ';
    digits := '1';
  End
  Else
    b := false;
  // Ausgabe mit oder ohne Nachkomma
  If st <> 0 Then Begin
    sts := format('%0.' + digits + 'd', [st]);
    If (s = 's') Then Begin // Bei Sekunden die endenden 0-en löschen
      For i := length(sts) Downto 1 Do Begin
        If sts[i] = '0' Then Begin
          system.delete(sts, i, 1);
        End
        Else Begin
          break;
        End;
      End;
    End;
    result := inttostr(Time_in_ms) + hs + sep + sts + s;
  End
  Else Begin
    result := inttostr(Time_in_ms) + s;
  End;
End;

Function LoadImageFile(Const Filename: String): TBitmap;
Var
  p: TPortableNetworkGraphic;
Begin
  result := TBitmap.Create;
  Try
    Case LowerCase(ExtractFileExt(Filename)) Of
      '.png': Begin
          p := TPortableNetworkGraphic.Create;
          Try
            p.LoadFromFile(Filename);
            result.Assign(p);
          Finally
            p.free;
          End;
        End;
      '.bmp': result.LoadFromFile(Filename);
    Else Begin
        Raise Exception.Create('Not supported file format.');
      End;
    End;
  Except
    On av: Exception Do Begin
      result.free;
      result := Nil;
      showmessage('Error, could not load ' + ExtractFileName(Filename) + ': ' + av.Message);
    End;
  End;
End;

{ TForm1 }

Procedure TForm1.Button1Click(Sender: TObject);
Var
  n: integer;
Begin
  n := strtointdef(edit1.text, 0);
  If n < 1 Then Begin
    showmessage('Error, N needs to be at least 1.');
    exit;
  End;
  If assigned(wfc) Then wfc.free;
  wfc := Nil;
  If assigned(pattern) Then Begin
    wfc := TWFC.Create;
    If (Not CheckBox3.Checked) Or (Not CheckBox2.Checked) Then CheckBox1.Checked := false; // TO show it to the user, wfc checks by itself
    Screen.Cursor := crHourGlass; // This could take a while
    Try
      wfc.InitFromImage(pattern, n, CheckBox1.Checked, Not CheckBox2.Checked, Not CheckBox3.Checked);
    Finally
      Screen.Cursor := crDefault;
    End;
    button2.Enabled := true;
  End
  Else Begin
    showmessage('Error, no image set.');
  End;
End;

Procedure TForm1.Button2Click(Sender: TObject);
Var
  t: int64;
  Dummy: TInfo;
  GridConstraints: TGridConstraints;
  i, j: Integer;
Begin
  If Not assigned(wfc) Then exit;
  If (strtointdef(edit2.text, 0) < 1) Or (strtointdef(edit3.text, 0) < 1) Then Begin
    showmessage('Error, invalid width or height.');
    exit;
  End;
  SetRunning(true);
  lt := GetTickCount64 - 2 * Refreshrate;
  wfc.OnUpdatedStep := @OnUpdatedStep;
  t := GetTickCount64;
  Try
    GridConstraints := Nil;
    For i := 0 To high(form2.Grid) Do Begin
      For j := 0 To high(form2.Grid[i]) Do Begin
        If Form2.Grid[i, j].forced Then Begin
          setlength(GridConstraints, high(GridConstraints) + 2);
          GridConstraints[high(GridConstraints)].x := i;
          GridConstraints[high(GridConstraints)].y := j;
          GridConstraints[high(GridConstraints)].col := Form2.Grid[i, j].Col;
        End;
      End;
    End;
    wfc.Run(strtointdef(edit2.text, 40), strtointdef(edit3.text, 40), GridConstraints);
  Except
    On av: exception Do Begin
      ShowMessage(av.Message);
      SetRunning(false);
      If CloseAfterRun Then close;
      exit;
    End;
  End;
  caption := 'Took ' + PrettyTime(GetTickCount64 - t);
  lt := GetTickCount64 - 2 * Refreshrate;
  Dummy.Backlog := 0;
  Dummy.CollapsedCells := 0;
  Dummy.TotalCellsToCollapse := 0;
  OnUpdatedStep(Nil, Dummy);
  SetRunning(false);
  If CloseAfterRun Then close;
End;

Procedure TForm1.Button3Click(Sender: TObject);
Begin
  If OpenPictureDialog1.Execute Then Begin
    LoadPattern(OpenPictureDialog1.FileName);
    form2.Button1.Click; // Reset Grid
  End;
End;

Procedure TForm1.Button4Click(Sender: TObject);
Var
  b: TBitmap;
  p: TPortableNetworkGraphic;
Begin
  If (Not assigned(wfc)) Or (Not wfc.HasImage) Then Begin
    showmessage('Error, nothing to export.');
    exit;
  End;
  If SaveDialog1.Execute Then Begin
    b := wfc.GetImage();
    p := TPortableNetworkGraphic.Create;
    p.Assign(b);
    b.free;
    p.SaveToFile(SaveDialog1.FileName);
    p.free;
  End;
End;

Procedure TForm1.Button5Click(Sender: TObject);
Begin
  If assigned(wfc) Then wfc.abort;
End;

Procedure TForm1.Button6Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm1.Button7Click(Sender: TObject);
Begin
  // Edit Preload
  If Not assigned(Pattern) Then exit;
  If (strtointdef(edit2.text, 0) < 1) Or (strtointdef(edit3.text, 0) < 1) Then Begin
    showmessage('Error, invalid width or height.');
    exit;
  End;
  form2.Init(Pattern, strtointdef(edit2.text, 40), strtointdef(edit3.text, 40));
  form2.ShowModal;
End;

Procedure TForm1.CheckBox1Click(Sender: TObject);
Begin
  button2.Enabled := false;
End;

Procedure TForm1.CheckBox2Click(Sender: TObject);
Begin
  button2.Enabled := false;
  If (Not CheckBox3.Checked) Or (Not CheckBox2.Checked) Then CheckBox1.Checked := false;
End;

Procedure TForm1.CheckBox3Click(Sender: TObject);
Begin
  button2.Enabled := false;
  If (Not CheckBox3.Checked) Or (Not CheckBox2.Checked) Then CheckBox1.Checked := false;
End;

Procedure TForm1.Edit1Change(Sender: TObject);
Begin
  button2.Enabled := false;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  // Abort if is running, wfc is still in use then -> Button2Click will close the form
  If Running Then Begin
    button5.Click;
    CloseAfterRun := true;
    CanClose := false;
    exit;
  End;
  // Now Free everything
  wfc.Free;
  wfc := Nil;
  If assigned(Pattern) Then Pattern.free;
  Pattern := Nil;
End;

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  Randomize;
  caption := 'Wave function collapse demo ver. 0.06';
  edit1.text := '3';
  edit2.text := '40';
  edit3.text := '40';
  CheckBox1.Checked := true; // Allow Rotate
  CheckBox2.Checked := true; // Allow Wrap vertical
  CheckBox3.Checked := true; // Allow Wrap Horizontal
  Pattern := Nil;
  Running := false;
  CloseAfterRun := false;
  label4.caption := '';
  label5.caption := '';

  If FileExists(ExtractFilePath(ParamStr(0)) + 'data' + PathDelim + 'demo-1.png') Then Begin
    LoadPattern(ExtractFilePath(ParamStr(0)) + 'data' + PathDelim + 'demo-1.png');
  End
  Else Begin
    button2.Enabled := false;
    button7.Enabled := false;
  End;
  // Debug
  //  LoadPattern('data' + PathDelim + 'demo-flowers.png');
  //  edit2.text := '100';
  //  edit3.text := '100';
  //  CheckBox1.Checked := false; // Allow Rotate
  //  CheckBox2.Checked := false; // Allow Wrap vertical
  //  CheckBox3.Checked := true; // Allow Wrap Horizontal
  // *)
End;

Procedure TForm1.SetRunning(Value: Boolean);
Begin
  // Everything that has influence on the result is locked until the run is finished
  Running := Value;
  button1.Enabled := Not Value;
  button2.Enabled := Not Value;
  button3.Enabled := Not Value;
  button7.Enabled := Not Value;
  edit1.Enabled := Not Value;
  CheckBox1.Enabled := Not Value;
  CheckBox2.Enabled := Not Value;
  CheckBox3.Enabled := Not Value;
  button5.visible := Value;
End;

Procedure TForm1.OnUpdatedStep(Sender: TObject; Const Info: TInfo);
Var
  aTick: Int64;
  b: TBitmap;
Begin
  If Not assigned(wfc) Then exit;
  aTick := GetTickCount64;
  If lt + Refreshrate <= aTick Then Begin
    lt := aTick;
    b := wfc.GetImage();
    Image1.Picture.Assign(b);
    b.free;
    Image1.Invalidate;
    If assigned(sender) Then Begin
      label4.caption := format(
        'Cells total: %d' + LineEnding +
        'Cells done: %d' + LineEnding +
        'Backlog: %d' + LineEnding + LineEnding +
        'Avail Waves: %d' + LineEnding +
        'Wave combi''s: %d'
        ,
        [info.TotalCellsToCollapse, info.CollapsedCells, info.Backlog, Info.WavesCount, info.WavesCombinationCount]);
    End
    Else Begin
      label4.Caption := '';
    End;
    Application.ProcessMessages;
  End;
End;

Procedure TForm1.LoadPattern(Const Filename: String);
Var
  b: TBitmap;
  cols: TIntArray;
  c: TColor;
  i, j: Integer;
Begin
  b := LoadImageFile(Filename);
  If Not assigned(b) Then exit; // Keep the actual pattern
  If assigned(Pattern) Then Pattern.free;
  Pattern := b;
  If assigned(Pattern) Then Begin
    cols := Nil;
    For i := 0 To Pattern.Width - 1 Do Begin
      For j := 0 To Pattern.Height - 1 Do Begin
        c := Pattern.Canvas.Pixels[i, j];
        If Not has(cols, c) Then push(cols, c);
      End;
    End;
    Image2.Picture.Assign(Pattern);
    button7.Enabled := true;
    label5.caption :=
      'Pattern info:' + LineEnding +
      'Width: ' + inttostr(Pattern.Width) + LineEnding +
      'Height: ' + inttostr(Pattern.Height) + LineEnding +
      'Colors: ' + inttostr(length(cols));

  End
  Else Begin
    Image2.Picture.Clear;
    button7.Enabled := false;
    label5.caption := '';
  End;
  button2.Enabled := false;
End;

End.

