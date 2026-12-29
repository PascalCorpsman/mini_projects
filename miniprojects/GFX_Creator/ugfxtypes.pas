(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of GFX Creator                                           *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)

Unit ugfxtypes;

{$MODE objfpc}{$H+}

Interface

Uses
  SysUtils;

Const
  GfxMinImageSize = 8;
  GfxMaxImageSize = 512;
  GfxDefaultImageSize = 128;
  GfxNoLayer = -1;
  GfxNoId = 0;

Type
  EGfxModelError = Class(Exception);
  TGfxId = Int64;
  TGfxIdArray = Array Of TGfxId;

  TGfxPosition = Record
    X, Y: Double;
  End;

  // Straight alpha: 0 is transparent, 255 is opaque; no platform pixel layout.
  TGfxColor = Record
    R, G, B, A: Byte;
  End;

  TGfxGradientStop = Record
    Percent: Integer;
    Color: TGfxColor;
  End;
  TGfxGradient = Array Of TGfxGradientStop;

  TGfxStroke = Record
    Color: TGfxColor;
    Width: Double;
  End;

  TGfxWave = Record
    Amplitude, Phase: Double;
    Cycles: Integer;
    HardStart, HardEnd: Boolean;
  End;

Const
  GfxDefaultWave: TGfxWave =
  (Amplitude: 0; Phase: 0; Cycles: 1; HardStart: False; HardEnd: False);
  GfxMaxWaveCycles = 64;

Type
  TGfxFillKind = (gfkSolid, gfkLinear, gfkRadial, gfkEdge);
  TGfxFill = Record
    Color: TGfxColor;
  End;

  TGfxSegmentKind = (gskLine, gskArc, gskCircle, gskBezier);
  TGfxCapKind = (gckRound, gckFlat, gckTriangle);
  TGfxNameKind = (gnLayer, gnPoint, gnSegment, gnArea);
  TGfxAntialiasing = (gaaNone, gaa2x2, gaa4x4, gaa8x8);

  TGfxBoundaryEdge = Record
    Kind: TGfxSegmentKind;
    PointAId, PointBId, ControlPointId: TGfxId;
    SegmentId: TGfxId;
    Reversed: Boolean;
  End;
  TGfxBoundary = Array Of TGfxBoundaryEdge;

  TGfxReference = Record
    LayerIndex: Integer;
    ObjectId: TGfxId;
  End;

Const
  AntialiasingKeys: Array[TGfxAntialiasing] Of String = ('none', '2x2', '4x4', '8x8');
  SegmentKeys: Array[TGfxSegmentKind] Of String = ('line', 'arc', 'circle', 'bezier');
  CapKeys: Array[TGfxCapKind] Of String = ('round', 'flat', 'triangle');

Function GfxPosition(AX, AY: Double): TGfxPosition;
Function GfxColor(AR, AG, AB, AA: Byte): TGfxColor;
Function TryGfxHexColor(Const AText: String; Out AColor: TGfxColor): Boolean;
Function GfxHexColor(Const AColor: TGfxColor): String;
Function GfxSameColor(Const A, B: TGfxColor): Boolean;
Procedure GfxValidateGradient(Const AStops: TGfxGradient);
Function GfxSameGradient(Const A, B: TGfxGradient): Boolean;
Function GfxGradientColor(Const AStops: TGfxGradient; APercent: Double;
  AOffset: Double = 0): TGfxColor;
Function GfxBoundaryEdge(AKind: TGfxSegmentKind; APointA, APointB: TGfxId;
  AControlPoint: TGfxId = GfxNoId; AReversed: Boolean = False): TGfxBoundaryEdge;
Function GfxEdgeStartId(Const AEdge: TGfxBoundaryEdge): TGfxId;
Procedure GfxRequireFinite(AValue: Double; Const AField: String);
Function GfxClampPosition(Const APosition: TGfxPosition): TGfxPosition;
Function GfxNormalizeStroke(Const AStroke: TGfxStroke): TGfxStroke;
Procedure GfxValidateWave(Const AWave: TGfxWave);
Procedure GfxValidateEdgeWidth(AWidth: Double);
Function GfxSameWave(Const A, B: TGfxWave): Boolean;

Implementation

Uses
  Math;

Function GfxSameColor(Const A, B: TGfxColor): Boolean;
Begin
  Result := (A.R = B.R) And (A.G = B.G) And (A.B = B.B) And (A.A = B.A);
End;

Function TryGfxHexColor(Const AText: String; Out AColor: TGfxColor): Boolean;
Var
  I: Integer;
Begin
  If (Length(AText) <> 9) Or (AText[1] <> '#') Then Exit(False);
  For I := 2 To 9 Do
    If Not (AText[I] In ['0'..'9', 'a'..'f', 'A'..'F']) Then Exit(False);
  AColor := GfxColor(StrToInt('$' + Copy(AText, 2, 2)), StrToInt('$' + Copy(AText, 4, 2)),
    StrToInt('$' + Copy(AText, 6, 2)), StrToInt('$' + Copy(AText, 8, 2)));
  Result := True;
End;

Function GfxHexColor(Const AColor: TGfxColor): String;
Begin
  Result := '#' + IntToHex(AColor.R, 2) + IntToHex(AColor.G, 2) +
    IntToHex(AColor.B, 2) + IntToHex(AColor.A, 2);
End;

Procedure GfxValidateGradient(Const AStops: TGfxGradient);
Var
  I: Integer;
Begin
  If Length(AStops) = 0 Then Exit;
  If (Length(AStops) < 2) Or (AStops[0].Percent <> 0) Or
    (AStops[High(AStops)].Percent <> 100) Then
    Raise EGfxModelError.Create('A gradient must start at 0% and end at 100%.');
  For I := 1 To High(AStops) Do
    If AStops[I].Percent <= AStops[I - 1].Percent Then
      Raise EGfxModelError.Create('Gradient stops must be in strictly increasing order.');
End;

Function GfxSameGradient(Const A, B: TGfxGradient): Boolean;
Var
  I: Integer;
Begin
  Result := False;
  If Length(A) <> Length(B) Then Exit;
  For I := 0 To High(A) Do
    If (A[I].Percent <> B[I].Percent) Or Not GfxSameColor(A[I].Color, B[I].Color) Then Exit;
  Result := True;
End;

Function GfxGradientColor(Const AStops: TGfxGradient; APercent: Double;
  AOffset: Double): TGfxColor;
Var
  L, R, M: Integer;
  T, WeightA, WeightB, Alpha: Double;
  A, B: TGfxColor;
Begin
  If AOffset <> 0 Then Begin
    // One period follows the stops forward and then backward.
    APercent := FMod(EnsureRange(APercent, 0.0, 100.0) + 2 * AOffset, 200);
    If APercent < 0 Then APercent := APercent + 200;
    If APercent > 100 Then APercent := 200 - APercent;
  End;
  If APercent <= 0 Then Exit(AStops[0].Color);
  If APercent >= 100 Then Exit(AStops[High(AStops)].Color);
  L := 0;
  R := High(AStops);
  While R - L > 1 Do Begin
    M := (L + R) Div 2;
    If APercent < AStops[M].Percent Then
      R := M
    Else
      L := M;
  End;
  T := (APercent - AStops[L].Percent) / (AStops[R].Percent - AStops[L].Percent);
  A := AStops[L].Color;
  B := AStops[R].Color;
  WeightA := (1 - T) * A.A;
  WeightB := T * B.A;
  Alpha := WeightA + WeightB;
  If Alpha = 0 Then Exit(GfxColor(0, 0, 0, 0));
  Result := GfxColor(Round((A.R * WeightA + B.R * WeightB) / Alpha),
    Round((A.G * WeightA + B.G * WeightB) / Alpha),
    Round((A.B * WeightA + B.B * WeightB) / Alpha), Round(Alpha));
End;

Procedure GfxValidateWave(Const AWave: TGfxWave);
Begin
  GfxRequireFinite(AWave.Amplitude, 'Wave amplitude');
  GfxRequireFinite(AWave.Phase, 'Wave phase');
  If (AWave.Amplitude < 0) Or (AWave.Amplitude > 1) Then
    Raise EGfxModelError.Create('Wave amplitude must be between zero and the image width.');
  If Abs(AWave.Phase) > 360 Then
    Raise EGfxModelError.Create('Wave phase must be between -360 and 360 degrees.');
  If (AWave.Cycles < 1) Or (AWave.Cycles > GfxMaxWaveCycles) Then
    Raise EGfxModelError.CreateFmt('Wave cycles must be between 1 and %d.', [GfxMaxWaveCycles]);
End;

Procedure GfxValidateEdgeWidth(AWidth: Double);
Begin
  GfxRequireFinite(AWidth, 'Edge width');
  If (AWidth <= 0) Or (AWidth > 1) Then
    Raise EGfxModelError.Create('Edge width must be positive and no greater than the image width.');
End;

Function GfxSameWave(Const A, B: TGfxWave): Boolean;
Begin
  Result := (A.Amplitude = B.Amplitude) And (A.Phase = B.Phase) And
    (A.Cycles = B.Cycles) And (A.HardStart = B.HardStart) And (A.HardEnd = B.HardEnd);
End;

Function GfxPosition(AX, AY: Double): TGfxPosition;
Begin
  Result.X := AX;
  Result.Y := AY;
End;

Function GfxColor(AR, AG, AB, AA: Byte): TGfxColor;
Begin
  Result.R := AR;
  Result.G := AG;
  Result.B := AB;
  Result.A := AA;
End;

Function GfxBoundaryEdge(AKind: TGfxSegmentKind; APointA, APointB: TGfxId;
  AControlPoint: TGfxId; AReversed: Boolean): TGfxBoundaryEdge;
Begin
  Result.Kind := AKind;
  Result.PointAId := APointA;
  Result.PointBId := APointB;
  Result.ControlPointId := AControlPoint;
  Result.SegmentId := GfxNoId;
  Result.Reversed := AReversed;
End;

Function GfxEdgeStartId(Const AEdge: TGfxBoundaryEdge): TGfxId;
Begin
  If AEdge.Reversed And (AEdge.Kind <> gskCircle) Then
    Result := AEdge.PointBId
  Else
    Result := AEdge.PointAId;
End;

Procedure GfxRequireFinite(AValue: Double; Const AField: String);
Begin
  If IsNan(AValue) Or IsInfinite(AValue) Then
    Raise EGfxModelError.Create(AField + ' must be finite.');
End;

Function ClampCoordinate(AValue: Double): Double;
Begin
  If AValue < -0.5 Then
    Result := -0.5
  Else If AValue > 0.5 Then
    Result := 0.5
  Else
    Result := AValue;
End;

Function GfxClampPosition(Const APosition: TGfxPosition): TGfxPosition;
Begin
  GfxRequireFinite(APosition.X, 'X');
  GfxRequireFinite(APosition.Y, 'Y');
  Result.X := ClampCoordinate(APosition.X);
  Result.Y := ClampCoordinate(APosition.Y);
End;

Function GfxNormalizeStroke(Const AStroke: TGfxStroke): TGfxStroke;
Begin
  GfxRequireFinite(AStroke.Width, 'Stroke width');
  Result := AStroke;
  If Result.Width < 0 Then
    Result.Width := 0;
End;

End.

