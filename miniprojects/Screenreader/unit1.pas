(******************************************************************************)
(* Screenreader                                                    13.01.2025 *)
(*                                                                            *)
(* Version     : 0.06                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : application to easy take one or multiple partly screenshots  *)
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
(* History     : 0.01 - Windows Version                                       *)
(*               0.02 - Portierung nach Linux                                 *)
(*               0.03 - Speedup Linuxport                                     *)
(*               0.04 - Editierbare Koordinaten                               *)
(*               0.05 - Store Settings                                        *)
(*               0.06 - Speedup Windows code                                  *)
(*               0.07 - Fix FPS Formula                                       *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
{$IFDEF Windows}
  windows,
{$ENDIF}
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  IniPropStorage;

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Edit4: TEdit;
    Edit5: TEdit;
    IniPropStorage1: TIniPropStorage;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Timer1: TTimer;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Edit4KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure Edit5KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure Timer1Timer(Sender: TObject);
  private
    StartTime: Int64;
    FrameCounter: integer;
    ImgCount: integer; // Anzahl der Bilder seit Programmstart
    Procedure PlotPs();
    Function TakeCoords(): Boolean;
    Procedure StopWithError(aMsg: String);
  public
    p1, p2: TPoint;
    Psel: Boolean;
    n: integer;
  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses
  lclintf, lcltype, math, IntfGraphics, fpImage, GraphType;

(*
 * Erzeugt einen Teil Screenshot und gibt diesen zurück, je nach OS unterschiedlich
 * damit es auch möglichst "schnell" geht ..
 *)

Function CaptureScreenRect(aTopLeft, aBottomRight: TPoint): TBitmap;
{$IFDEF WINDOWS}
Var
  ScreenDC: HDC;
Begin
  Result := TBitmap.Create;
  Result.Width := abs(aBottomRight.X - aTopLeft.X) + 1;
  Result.Height := abs(aBottomRight.Y - aTopLeft.Y) + 1;
  Result.Canvas.Brush.Color := clWhite;
  Result.Canvas.FillRect(0, 0, Result.Width, Result.Height);
  ScreenDC := GetDC(GetDesktopWindow);
  BitBlt(Result.Canvas.Handle, 0, 0, Result.Width, Result.Height, ScreenDC,
    Screen.DesktopLeft + min(aBottomRight.X, aTopLeft.X),
    Screen.DesktopTop + min(aBottomRight.Y, aTopLeft.Y),
    SRCCOPY);
  ReleaseDC(0, ScreenDC);
End;
{$ENDIF}
{$IFDEF LINUX}
Var
  ScreenDC: HDC;
  IntfImg: TLazIntfImage;
  R: TRect;
  RawImage: TRawImage;
Begin
  result := TBitmap.Create;
  ScreenDC := GetDC(0);
  IntfImg := TLazIntfImage.Create(0, 0, []);
  Try
    R.TopLeft := aTopLeft;
    // Wie unter Windows gehört der rechte untere Punkt mit zum Bild
    R.BottomRight := point(aBottomRight.X + 1, aBottomRight.Y + 1);
    If Not RawImage_FromDevice(RawImage, ScreenDC, R) Then Begin
      FreeAndNil(result);
      Raise FPImageException.Create('Failed to get raw image from device');
    End;
    IntfImg.SetRawImage(RawImage);
    result.LoadFromIntfImage(IntfImg);
  Finally
    IntfImg.free;
    ReleaseDC(0, ScreenDC);
  End;
End;
{$ENDIF}

(*
 * Wandelt "x / y" in einen Punkt um, false wenn das nicht geht.
 *)

Function TryStrToCoord(Const aText: String; Out aPoint: TPoint): Boolean;
Var
  i: Integer;
Begin
  i := pos('/', aText);
  aPoint := point(0, 0);
  result := (i > 0) And
    TryStrToInt(trim(copy(aText, 1, i - 1)), aPoint.X) And
    TryStrToInt(trim(copy(aText, i + 1, length(aText))), aPoint.Y);
End;

{ TForm1 }

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm1.Button3Click(Sender: TObject);
Var
  p, t: TPoint;
Begin
  // Von Hand eingegebene, noch nicht bestätigte Koordinaten nicht verlieren
  If TryStrToCoord(Edit4.Text, t) Then p1 := t;
  If TryStrToCoord(Edit5.Text, t) Then p2 := t;
  // Einlesen der Cursor Positionen
  p := Mouse.CursorPos;
  If Psel Then Begin
    p2 := p;
  End
  Else Begin
    p1 := p;
  End;
  Psel := Not Psel;
  PlotPs();
End;

Procedure TForm1.Button4Click(Sender: TObject);
Var
  t: Integer;
  delta: Int64;
Begin
  If Timer1.Enabled Then Begin
    Timer1.Enabled := false;
    If CheckBox2.Checked Then Begin
      delta := GetTickCount64() - StartTime;
      If FrameCounter <> 0 Then Begin
        showmessage(format('Took %d images with a avg of %0.2f FPS', [FrameCounter, (FrameCounter * 1000) / delta]));
      End
      Else Begin
        showmessage('No images taken.');
      End;
    End;
    Button4.Caption := 'start capturing';
  End
  Else Begin
    (* Auf Windows erhöhen wir die angeforderten FPS ein kleines Bisschen, weil da irgendwie alles langsammer ist ..*)
    If Not TakeCoords() Then exit;
    t := 1000 Div max(1, strtointdef(edit1.text, 0){$IFDEF Windows} + 4{$ENDIF}); // Umrechnen FPS in ms pro Periode
    Timer1.Interval := max(10, t);
    Button4.Caption := 'stop capturing';
    StartTime := GetTickCount64();
    FrameCounter := 0;
    Timer1.Enabled := true;
  End;
End;

Procedure TForm1.Button5Click(Sender: TObject);
Var
  s: String;
Begin
  s := Edit2.text;
  If SelectDirectory('Select folder for the screenshots', s, s) Then Begin
    Edit2.text := s;
  End;
End;

Procedure TForm1.Edit4KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Var
  p: TPoint;
Begin
  If key = VK_RETURN Then Begin
    If TryStrToCoord(Edit4.Text, p) Then Begin
      p1 := p;
      showmessage('new coords set.');
    End
    Else Begin
      showmessage('Error, during convertion, no changes made.');
    End;
  End;
End;

Procedure TForm1.Edit5KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Var
  p: TPoint;
Begin
  If key = VK_RETURN Then Begin
    If TryStrToCoord(Edit5.Text, p) Then Begin
      p2 := p;
      showmessage('new coords set.');
    End
    Else Begin
      showmessage('Error, during convertion, no changes made.');
    End;
  End;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  IniPropStorage1.WriteInteger('p1x', p1.X);
  IniPropStorage1.WriteInteger('p1y', p1.y);
  IniPropStorage1.WriteInteger('p2x', p2.X);
  IniPropStorage1.WriteInteger('p2y', p2.y);
End;

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  caption := 'Screeny ver. 0.07';
  Constraints.MinHeight := Height;
  Constraints.MaxHeight := Height;
  Constraints.MinWidth := Width;
  p1 := point(0, 0);
  p2 := point(Screen.Width - 1, Screen.Height - 1); // Default = Ganzer Bildschirm
  p1.x := IniPropStorage1.ReadInteger('p1x', p1.x);
  p1.y := IniPropStorage1.ReadInteger('p1y', p1.y);
  p2.x := IniPropStorage1.ReadInteger('p2x', p2.x);
  p2.y := IniPropStorage1.ReadInteger('p2y', p2.y);
  PlotPs();
  label2.caption :=
    'Time [ms]: ' + LineEnding +
    'max FPS:' + LineEnding +
    'Imgcount: ';
  label7.caption := '';
  edit1.text := '25';
  edit3.text := 'screenshoot';
  Edit2.text := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'tmp';
  n := 0;
  ImgCount := 0;
End;

Procedure TForm1.Timer1Timer(Sender: TObject);
Var
  bm: TBitmap;
  d: QWord;
  s, ext: String;
  png: TPortableNetworkGraphic;
Begin
  d := GetTickCount64();
  s := IncludeTrailingBackslash(Edit2.text);
  If Not ForceDirectories(s) Then Begin
    StopWithError('Error, could not create : ' + s);
    exit;
  End;
  ext := '.bmp';
  If CheckBox1.Checked Then ext := '.png';
  // Keine Bilder aus einem früheren Lauf überschreiben
  While FileExists(s + edit3.text + format('%0.5d', [n]) + ext) Do
    inc(n);
  bm := Nil;
  png := Nil;
  Try
    Try
      bm := CaptureScreenRect(point(min(p1.x, p2.x), min(p1.y, p2.Y)), point(max(p1.x, p2.x), max(p1.y, p2.Y)));
      If CheckBox1.Checked Then Begin
        png := TPortableNetworkGraphic.Create;
        png.Assign(bm);
        png.SaveToFile(s + edit3.text + format('%0.5d', [n]) + ext);
      End
      Else Begin
        bm.SaveToFile(s + edit3.text + format('%0.5d', [n]) + ext);
      End;
    Finally
      png.free;
      bm.Free;
    End;
  Except
    On av: exception Do Begin
      StopWithError(av.Message);
      exit;
    End;
  End;
  inc(n);
  inc(ImgCount);
  inc(FrameCounter);
  d := GetTickCount64() - d;
  label7.caption :=
    inttostr(d) + LineEnding +
    inttostr(1000 Div max(d, 1)) + LineEnding +
    inttostr(ImgCount);
End;

Procedure TForm1.StopWithError(aMsg: String);
Begin
  // Bei "1 screenshot" läuft der Timer nicht, Button4Click würde ihn dann starten
  If Timer1.Enabled Then Button4Click(Nil);
  showmessage(aMsg);
End;

(*
 * Übernimmt die Koordinaten aus den Eingabefeldern, auch ohne Return
 *)

Function TForm1.TakeCoords(): Boolean;
Var
  a, b: TPoint;
Begin
  result := TryStrToCoord(Edit4.Text, a) And TryStrToCoord(Edit5.Text, b);
  If Not result Then Begin
    showmessage('Error, P1 and P2 need to have the format "x / y".');
    exit;
  End;
  p1 := a;
  p2 := b;
End;

Procedure TForm1.PlotPs();
Begin
  edit4.text := format('%d / %d', [p1.x, p1.y]);
  edit5.text := format('%d / %d', [p2.x, p2.y]);
  // Anzeigen, welcher Punkt als nächstes gesetzt wird
  If Psel Then Begin
    Button3.Caption := 'Set P2 by mousepos';
  End
  Else Begin
    Button3.Caption := 'Set P1 by mousepos';
  End;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Begin
  // Macht genau 1 Bild
  If Not TakeCoords() Then exit;
  Timer1Timer(Nil);
End;

End.

