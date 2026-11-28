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

unit ugfxtypes;

{$mode objfpc}{$H+}

interface

uses
  SysUtils;

const
  GfxMinImageSize = 8;
  GfxMaxImageSize = 512;
  GfxDefaultImageSize = 128;
  GfxNoLayer = -1;
  GfxNoId = 0;

type
  EGfxModelError = class(Exception);
  TGfxId = Int64;
  TGfxIdArray = array of TGfxId;

  TGfxPosition = record
    X, Y: Double;
  end;

  // Straight alpha: 0 is transparent, 255 is opaque; no platform pixel layout.
  TGfxColor = record
    R, G, B, A: Byte;
  end;

  TGfxGradientStop = record
    Percent: Integer;
    Color: TGfxColor;
  end;
  TGfxGradient = array of TGfxGradientStop;

  TGfxStroke = record
    Color: TGfxColor;
    Width: Double;
  end;

  TGfxWave = record
    Amplitude, Phase: Double;
    Cycles: Integer;
    HardStart, HardEnd: Boolean;
  end;

const
  GfxDefaultWave: TGfxWave =
    (Amplitude: 0; Phase: 0; Cycles: 1; HardStart: False; HardEnd: False);
  GfxMaxWaveCycles = 64;

type
  TGfxFillKind = (gfkSolid, gfkLinear, gfkRadial);
  TGfxFill = record
    Color: TGfxColor;
  end;

  TGfxSegmentKind = (gskLine, gskArc, gskCircle, gskBezier);
  TGfxNameKind = (gnLayer, gnPoint, gnSegment, gnArea);
  TGfxAntialiasing = (gaaNone, gaa2x2, gaa4x4, gaa8x8);

  TGfxBoundaryEdge = record
    Kind: TGfxSegmentKind;
    PointAId, PointBId, ControlPointId: TGfxId;
    SegmentId: TGfxId;
    Reversed: Boolean;
  end;
  TGfxBoundary = array of TGfxBoundaryEdge;

  TGfxReference = record
    LayerIndex: Integer;
    ObjectId: TGfxId;
  end;

function GfxPosition(AX, AY: Double): TGfxPosition;
function GfxColor(AR, AG, AB, AA: Byte): TGfxColor;
function GfxSameColor(const A, B: TGfxColor): Boolean;
procedure GfxValidateGradient(const AStops: TGfxGradient);
function GfxSameGradient(const A, B: TGfxGradient): Boolean;
function GfxGradientColor(const AStops: TGfxGradient; APercent: Double): TGfxColor;
function GfxBoundaryEdge(AKind: TGfxSegmentKind; APointA, APointB: TGfxId;
  AControlPoint: TGfxId = GfxNoId; AReversed: Boolean = False): TGfxBoundaryEdge;
function GfxEdgeStartId(const AEdge: TGfxBoundaryEdge): TGfxId;
procedure GfxRequireFinite(AValue: Double; const AField: String);
function GfxClampPosition(const APosition: TGfxPosition): TGfxPosition;
function GfxNormalizeStroke(const AStroke: TGfxStroke): TGfxStroke;
procedure GfxValidateWave(const AWave: TGfxWave);
function GfxSameWave(const A, B: TGfxWave): Boolean;

implementation

uses
  Math;

function GfxSameColor(const A, B: TGfxColor): Boolean;
begin
  Result := (A.R = B.R) and (A.G = B.G) and (A.B = B.B) and (A.A = B.A);
end;

procedure GfxValidateGradient(const AStops: TGfxGradient);
var
  I: Integer;
begin
  if Length(AStops) = 0 then Exit;
  if (Length(AStops) < 2) or (AStops[0].Percent <> 0) or
    (AStops[High(AStops)].Percent <> 100) then
    raise EGfxModelError.Create('A gradient must start at 0% and end at 100%.');
  for I := 1 to High(AStops) do
    if AStops[I].Percent <= AStops[I - 1].Percent then
      raise EGfxModelError.Create('Gradient stops must be in strictly increasing order.');
end;

function GfxSameGradient(const A, B: TGfxGradient): Boolean;
var
  I: Integer;
begin
  Result := False;
  if Length(A) <> Length(B) then Exit;
  for I := 0 to High(A) do
    if (A[I].Percent <> B[I].Percent) or not GfxSameColor(A[I].Color, B[I].Color) then Exit;
  Result := True;
end;

function GfxGradientColor(const AStops: TGfxGradient; APercent: Double): TGfxColor;
var
  L, R, M: Integer;
  T, WeightA, WeightB, Alpha: Double;
  A, B: TGfxColor;
begin
  if APercent <= 0 then Exit(AStops[0].Color);
  if APercent >= 100 then Exit(AStops[High(AStops)].Color);
  L := 0;
  R := High(AStops);
  while R - L > 1 do begin
    M := (L + R) div 2;
    if APercent < AStops[M].Percent then R := M else L := M;
  end;
  T := (APercent - AStops[L].Percent) / (AStops[R].Percent - AStops[L].Percent);
  A := AStops[L].Color;
  B := AStops[R].Color;
  WeightA := (1 - T) * A.A;
  WeightB := T * B.A;
  Alpha := WeightA + WeightB;
  if Alpha = 0 then Exit(GfxColor(0, 0, 0, 0));
  Result := GfxColor(Round((A.R * WeightA + B.R * WeightB) / Alpha),
    Round((A.G * WeightA + B.G * WeightB) / Alpha),
    Round((A.B * WeightA + B.B * WeightB) / Alpha), Round(Alpha));
end;

procedure GfxValidateWave(const AWave: TGfxWave);
begin
  GfxRequireFinite(AWave.Amplitude, 'Wave amplitude');
  GfxRequireFinite(AWave.Phase, 'Wave phase');
  if (AWave.Amplitude < 0) or (AWave.Amplitude > 1) then
    raise EGfxModelError.Create('Wave amplitude must be between zero and the image width.');
  if Abs(AWave.Phase) > 360 then
    raise EGfxModelError.Create('Wave phase must be between -360 and 360 degrees.');
  if (AWave.Cycles < 1) or (AWave.Cycles > GfxMaxWaveCycles) then
    raise EGfxModelError.CreateFmt('Wave cycles must be between 1 and %d.', [GfxMaxWaveCycles]);
end;

function GfxSameWave(const A, B: TGfxWave): Boolean;
begin
  Result := (A.Amplitude = B.Amplitude) and (A.Phase = B.Phase) and
    (A.Cycles = B.Cycles) and (A.HardStart = B.HardStart) and (A.HardEnd = B.HardEnd);
end;

function GfxPosition(AX, AY: Double): TGfxPosition;
begin
  Result.X := AX;
  Result.Y := AY;
end;

function GfxColor(AR, AG, AB, AA: Byte): TGfxColor;
begin
  Result.R := AR;
  Result.G := AG;
  Result.B := AB;
  Result.A := AA;
end;

function GfxBoundaryEdge(AKind: TGfxSegmentKind; APointA, APointB: TGfxId;
  AControlPoint: TGfxId; AReversed: Boolean): TGfxBoundaryEdge;
begin
  Result.Kind := AKind;
  Result.PointAId := APointA;
  Result.PointBId := APointB;
  Result.ControlPointId := AControlPoint;
  Result.SegmentId := GfxNoId;
  Result.Reversed := AReversed;
end;

function GfxEdgeStartId(const AEdge: TGfxBoundaryEdge): TGfxId;
begin
  if AEdge.Reversed and (AEdge.Kind <> gskCircle) then
    Result := AEdge.PointBId
  else
    Result := AEdge.PointAId;
end;

procedure GfxRequireFinite(AValue: Double; const AField: String);
begin
  if IsNan(AValue) or IsInfinite(AValue) then
    raise EGfxModelError.Create(AField + ' must be finite.');
end;

function ClampCoordinate(AValue: Double): Double;
begin
  if AValue < -0.5 then
    Result := -0.5
  else if AValue > 0.5 then
    Result := 0.5
  else
    Result := AValue;
end;

function GfxClampPosition(const APosition: TGfxPosition): TGfxPosition;
begin
  GfxRequireFinite(APosition.X, 'X');
  GfxRequireFinite(APosition.Y, 'Y');
  Result.X := ClampCoordinate(APosition.X);
  Result.Y := ClampCoordinate(APosition.Y);
end;

function GfxNormalizeStroke(const AStroke: TGfxStroke): TGfxStroke;
begin
  GfxRequireFinite(AStroke.Width, 'Stroke width');
  Result := AStroke;
  if Result.Width < 0 then
    Result.Width := 0;
end;

end.
