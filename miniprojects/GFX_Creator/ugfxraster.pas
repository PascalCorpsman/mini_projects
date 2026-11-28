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

unit ugfxraster;

{$mode objfpc}{$H+}

interface

uses
  ugfxtypes, ugfxmodel;

type
  TGfxPixels = array of TGfxColor;

// Row-major straight RGBA, top row first. Area boundaries still use straight edges.
function RenderGfxDocument(ADocument: TGfxDocument): TGfxPixels;
function TryAreaInteriorPoint(Area: TGfxArea; out Position: TGfxPosition): Boolean;

implementation

uses
  Math;

type
  TPremultiplied = record
    R, G, B, A: Single;
  end;
  TSampleBuffer = array of TPremultiplied;
  TContour = array of TGfxPosition;
  TBounds = record
    Left, Top, Right, Bottom: Integer;
  end;
  TStrokeMask = record
    Bounds: TBounds;
    Stride: Integer;
    Covered: array of Boolean;
    Nearest: array of record
      DistanceSquared, Normal: Single;
    end;
  end;
  PStrokeMask = ^TStrokeMask;
  TStrokeJoin = record
    Active, OwnsSeam: Boolean;
    Split, Bevel: TGfxPosition;
    BevelOffset, Extent: Double;
  end;
  TStrokeJoins = array of TStrokeJoin;

function ToSample(const P: TGfxPosition; ASize: Integer): TGfxPosition;
begin
  Result := GfxPosition((P.X + 0.5) * ASize, (0.5 - P.Y) * ASize);
end;

function Premultiply(const C: TGfxColor): TPremultiplied;
begin
  Result.A := C.A / 255;
  Result.R := C.R * Result.A;
  Result.G := C.G * Result.A;
  Result.B := C.B * Result.A;
end;

procedure Over(var Dest: TPremultiplied; const Source: TPremultiplied);
var
  Remaining: Single;
begin
  Remaining := 1 - Source.A;
  Dest.R := Source.R + Dest.R * Remaining;
  Dest.G := Source.G + Dest.G * Remaining;
  Dest.B := Source.B + Dest.B * Remaining;
  Dest.A := Source.A + Dest.A * Remaining;
end;

function SampleBounds(AX1, AY1, AX2, AY2: Double; ASize: Integer): TBounds;
begin
  Result.Left := Floor(Max(0.0, AX1));
  Result.Top := Floor(Max(0.0, AY1));
  Result.Right := Ceil(Min(ASize, AX2)) - 1;
  Result.Bottom := Ceil(Min(ASize, AY2)) - 1;
end;

function TryArcCenter(const A, B, Control: TGfxPosition;
  out Center: TGfxPosition; out ControlSide: Double): Boolean; forward;

procedure AppendContourPoint(var Contour: TContour; var Count: Integer;
  const P: TGfxPosition);
begin
  if Count = Length(Contour) then SetLength(Contour, Max(8, Count * 2));
  Contour[Count] := P;
  Inc(Count);
end;

procedure AppendBezier(var Contour: TContour; var Count: Integer;
  const A, C1, C2, B: TGfxPosition); forward;

function ArcSweep(const A, B, Center: TGfxPosition; Side: Double): Double;
begin
  Result := ArcTan2(B.Y - Center.Y, B.X - Center.X) -
    ArcTan2(A.Y - Center.Y, A.X - Center.X);
  if (Side < 0) and (Result < 0) then Result := Result + 2 * Pi;
  if (Side > 0) and (Result > 0) then Result := Result - 2 * Pi;
end;

function MakeWavePath(Segment: TGfxSegment; ASize: Integer): TContour;
const
  LookupSteps = 1024;
  TangentTolerance = 1e-8;
var
  Wave: TGfxWave;
  Kind: TGfxSegmentKind;
  A, B, C1, C2, Center, P, Tangent: TGfxPosition;
  StartAngle, Sweep, Radius, Side, Angle, DX, DY, L, Amplitude, Phase,
    T, U, Fraction, Fade, Offset, Distance, TangentLength: Double;
  LengthAt: array of Double;
  Cusps: array[0..1] of Double;
  I, J, Steps, LookupIndex, CuspCount: Integer;

  function BezierPoint(T: Double): TGfxPosition;
  var
    U, W0, W1, W2, W3: Double;
  begin
    U := 1 - T;
    W0 := U * U * U; W1 := 3 * U * U * T;
    W2 := 3 * U * T * T; W3 := T * T * T;
    Result := GfxPosition(W0 * A.X + W1 * C1.X + W2 * C2.X + W3 * B.X,
      W0 * A.Y + W1 * C1.Y + W2 * C2.Y + W3 * B.Y);
  end;

  function BezierTangent(T: Double): TGfxPosition;
  var
    U: Double;
  begin
    U := 1 - T;
    Result := GfxPosition(Sqr(U) * (C1.X - A.X) + 2 * U * T * (C2.X - C1.X) +
      Sqr(T) * (B.X - C2.X), Sqr(U) * (C1.Y - A.Y) +
      2 * U * T * (C2.Y - C1.Y) + Sqr(T) * (B.Y - C2.Y));
  end;

  procedure FindCusps;
  var
    QA, QB, QC, Scale, Discriminant, Root, D0, D1, D2: Double;

    procedure CheckRoot(Root: Double);
    var
      V: TGfxPosition;
      Index: Integer;
      Position: Double;
    begin
      if (Root <= 0) or (Root >= 1) then Exit;
      V := BezierTangent(Root);
      if Hypot(V.X, V.Y) > L * TangentTolerance then Exit;
      Position := Root * LookupSteps;
      Index := Min(LookupSteps - 1, Floor(Position));
      Cusps[CuspCount] := LengthAt[Index] + (Position - Index) *
        (LengthAt[Index + 1] - LengthAt[Index]);
      Inc(CuspCount);
    end;

  begin
    if Max(Max(Abs(C1.X - A.X), Abs(C2.X - C1.X)), Abs(B.X - C2.X)) >=
      Max(Max(Abs(C1.Y - A.Y), Abs(C2.Y - C1.Y)), Abs(B.Y - C2.Y)) then begin
      D0 := C1.X - A.X; D1 := C2.X - C1.X; D2 := B.X - C2.X;
    end
    else begin
      D0 := C1.Y - A.Y; D1 := C2.Y - C1.Y; D2 := B.Y - C2.Y;
    end;
    QA := D0 - 2 * D1 + D2; QB := 2 * (D1 - D0); QC := D0;
    Scale := Max(Max(Abs(QA), Abs(QB)), Abs(QC));
    if Abs(QA) <= Scale * TangentTolerance then begin
      if Abs(QB) > Scale * TangentTolerance then CheckRoot(-QC / QB);
      Exit;
    end;
    Discriminant := Sqr(QB) - 4 * QA * QC;
    if Discriminant < -Sqr(Scale * TangentTolerance) then Exit;
    Root := Sqrt(Max(0.0, Discriminant));
    CheckRoot((-QB - Root) / (2 * QA));
    if Root > 0 then CheckRoot((-QB + Root) / (2 * QA));
  end;

begin
  Result := nil;
  Wave := Segment.Wave;
  if Wave.Amplitude = 0 then Exit;
  A := ToSample(Segment.PointA.Position, ASize);
  B := ToSample(Segment.PointB.Position, ASize);
  Kind := Segment.Kind;
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  L := Hypot(DX, DY);
  Amplitude := Wave.Amplitude * ASize;
  Phase := DegToRad(Wave.Phase);
  Steps := Wave.Cycles * Max(32, Ceil(8 * Sqrt(Amplitude)));
  CuspCount := 0;
  LookupIndex := 0;
  Radius := 0;
  Sweep := 0;
  StartAngle := 0;
  Center := A;
  if Kind = gskArc then begin
    C1 := ToSample(Segment.ControlPoint.Position, ASize);
    if TryArcCenter(A, B, C1, Center, Side) then begin
      Radius := Hypot(A.X - Center.X, A.Y - Center.Y);
      StartAngle := ArcTan2(A.Y - Center.Y, A.X - Center.X);
      Sweep := ArcSweep(A, B, Center, Side);
    end
    else Kind := gskLine;
  end;
  if Kind = gskCircle then begin
    Radius := L;
    if Radius = 0 then Exit;
    StartAngle := ArcTan2(DY, DX);
    Sweep := -2 * Pi;
  end;
  if Kind in [gskArc, gskCircle] then
    Steps := Max(Steps, Ceil(Min(4096, Abs(Sweep) * Sqrt(Radius + Amplitude))));
  if Kind = gskBezier then begin
    C1 := ToSample(Segment.ControlPoint.Position, ASize);
    C2 := ToSample(Segment.ControlPoint2.Position, ASize);
    LengthAt := nil;
    SetLength(LengthAt, LookupSteps + 1);
    P := A;
    for I := 1 to LookupSteps do begin
      Tangent := BezierPoint(I / LookupSteps);
      LengthAt[I] := LengthAt[I - 1] + Hypot(Tangent.X - P.X, Tangent.Y - P.Y);
      P := Tangent;
    end;
    L := LengthAt[LookupSteps];
    if L = 0 then Exit;
    FindCusps;
    Steps := Max(Steps, LookupSteps);
  end;
  if (Kind = gskLine) and (L = 0) then Exit;
  SetLength(Result, Steps + 1);
  for I := 0 to Steps do begin
    T := I / Steps;
    Fade := 1;
    if Kind <> gskCircle then begin
      if not Wave.HardStart then Fade := Min(Fade, 2 * Wave.Cycles * T);
      if not Wave.HardEnd then Fade := Min(Fade, 2 * Wave.Cycles * (1 - T));
    end;
    Distance := L * T;
    for J := 0 to CuspCount - 1 do
      Fade := Min(Fade, 2 * Wave.Cycles * Abs(Distance - Cusps[J]) / L);
    if (I = 0) or (I = Steps) then Offset := Sin(Phase)
    else Offset := Sin(Phase + 2 * Pi * Wave.Cycles * T);
    Offset := Amplitude * Offset * Sqr(Fade) * (3 - 2 * Fade);
    case Kind of
      gskLine:
        Result[I] := GfxPosition(A.X + DX * T + DY / L * Offset,
          A.Y + DY * T - DX / L * Offset);
      gskArc, gskCircle:
        begin
          Angle := StartAngle + Sweep * T;
          U := Max(0.0, Radius + Offset);
          if (Kind = gskArc) and ((I = 0) or (I = Steps)) then begin
            if I = 0 then P := A else P := B;
            Result[I] := GfxPosition(P.X + (P.X - Center.X) / Radius * (U - Radius),
              P.Y + (P.Y - Center.Y) / Radius * (U - Radius));
          end
          else Result[I] := GfxPosition(Center.X + U * Cos(Angle), Center.Y + U * Sin(Angle));
        end;
      gskBezier:
        begin
          while (LookupIndex < LookupSteps - 1) and (LengthAt[LookupIndex + 1] < Distance) do
            Inc(LookupIndex);
          U := LengthAt[LookupIndex + 1] - LengthAt[LookupIndex];
          Fraction := 0;
          if U > 0 then Fraction := (Distance - LengthAt[LookupIndex]) / U;
          U := (LookupIndex + Fraction) / LookupSteps;
          if I = Steps then U := 1;
          P := BezierPoint(U);
          Tangent := BezierTangent(U);
          TangentLength := Hypot(Tangent.X, Tangent.Y);
          if (TangentLength <= L * TangentTolerance) and ((I = 0) or (I = Steps)) then begin
            if I = 0 then Tangent := BezierTangent(1 / LookupSteps)
            else Tangent := BezierTangent(1 - 1 / LookupSteps);
            TangentLength := Hypot(Tangent.X, Tangent.Y);
          end;
          if TangentLength > L * TangentTolerance then
            P := GfxPosition(P.X + Tangent.Y / TangentLength * Offset,
              P.Y - Tangent.X / TangentLength * Offset);
          Result[I] := P;
        end;
    end;
  end;
  if Kind = gskCircle then Result[Steps] := Result[0];
end;

procedure AppendArc(var Contour: TContour; var Count: Integer;
  const A, Control, B: TGfxPosition);
var
  Center: TGfxPosition;
  Side, Radius, StartAngle, Sweep, Angle: Double;
  I, Steps: Integer;
begin
  AppendContourPoint(Contour, Count, A);
  if not TryArcCenter(A, B, Control, Center, Side) then Exit;
  Radius := Hypot(A.X - Center.X, A.Y - Center.Y);
  StartAngle := ArcTan2(A.Y - Center.Y, A.X - Center.X);
  Sweep := ArcSweep(A, B, Center, Side);
  Steps := Max(1, Ceil(Min(4096, Abs(Sweep) * Sqrt(Radius))));
  for I := 1 to Steps - 1 do begin
    Angle := StartAngle + Sweep * (I / Steps);
    AppendContourPoint(Contour, Count,
      GfxPosition(Center.X + Radius * Cos(Angle), Center.Y + Radius * Sin(Angle)));
  end;
end;

function BuildAreaContour(Area: TGfxArea; ASize: Integer): TContour;
var
  WavePath: TContour;
  Edge: TGfxBoundaryEdge;
  Segment: TGfxSegment;
  A, B, C1, C2: TGfxPosition;
  StartId, EndId: TGfxId;
  I, J, Count: Integer;
begin
  Result := nil;
  Count := 0;
  for I := 0 to Area.BoundaryCount - 1 do begin
    Edge := Area.Boundary[I];
    if Edge.Kind <> gskLine then
      raise EGfxModelError.CreateFmt('The preview does not support standalone curved edges in area "%s" yet.',
        [Area.Name]);
    StartId := GfxEdgeStartId(Edge);
    if Edge.Reversed then EndId := Edge.PointAId else EndId := Edge.PointBId;
    A := ToSample(Area.Layer.RequirePoint(StartId).Position, ASize);
    Segment := Area.BoundarySegment(I);
    if Segment = nil then begin
      AppendContourPoint(Result, Count, A);
      Continue;
    end;
    B := ToSample(Area.Layer.RequirePoint(EndId).Position, ASize);
    WavePath := MakeWavePath(Segment, ASize);
    if (Length(WavePath) > 0) or (Segment.Kind = gskLine) then begin
      AppendContourPoint(Result, Count, A);
      if Length(WavePath) > 0 then begin
        if StartId = Segment.PointAId then
          for J := 0 to High(WavePath) do AppendContourPoint(Result, Count, WavePath[J])
        else
          for J := High(WavePath) downto 0 do AppendContourPoint(Result, Count, WavePath[J]);
        AppendContourPoint(Result, Count, B);
      end;
      Continue;
    end;
    C1 := ToSample(Segment.ControlPoint.Position, ASize);
    if Segment.Kind = gskArc then
      AppendArc(Result, Count, A, C1, B)
    else begin
      C2 := ToSample(Segment.ControlPoint2.Position, ASize);
      if StartId = Segment.PointAId then AppendBezier(Result, Count, A, C1, C2, B)
      else AppendBezier(Result, Count, A, C2, C1, B);
    end;
  end;
  SetLength(Result, Count);
end;

function TryContourCrossing(const A, B: TGfxPosition; Y: Double; out X: Double): Boolean; inline;
begin
  Result := (A.Y > Y) <> (B.Y > Y);
  if Result then X := A.X + (Y - A.Y) * (B.X - A.X) / (B.Y - A.Y);
end;

function TryAreaInteriorPoint(Area: TGfxArea; out Position: TGfxPosition): Boolean;
var
  Contour: TContour;
  Crossings: array of Double;
  Vertex: TGfxPosition;
  Size: Integer;
  MinY, MaxY, MidY, Lo, Hi: Double;

  function FindInterval(Y: Double; out Point: TGfxPosition): Boolean;
  var
    I, J, K, Count: Integer;
    X, LeftX, RightX, BestWidth: Double;
  begin
    Count := 0;
    J := High(Contour);
    for I := 0 to High(Contour) do begin
      if TryContourCrossing(Contour[I], Contour[J], Y, X) then begin
        K := Count;
        while (K > 0) and (Crossings[K - 1] > X) do begin
          Crossings[K] := Crossings[K - 1];
          Dec(K);
        end;
        Crossings[K] := X;
        Inc(Count);
      end;
      J := I;
    end;
    BestWidth := 0;
    I := 0;
    while I + 1 < Count do begin
      LeftX := Max(0, Crossings[I]);
      RightX := Min(Size, Crossings[I + 1]);
      if RightX - LeftX > BestWidth then begin
        BestWidth := RightX - LeftX;
        Point := GfxPosition((LeftX + RightX) / (2 * Size) - 0.5, 0.5 - Y / Size);
      end;
      Inc(I, 2);
    end;
    Result := BestWidth > 0;
  end;

begin
  Size := Area.Layer.Document.ImageSize;
  Contour := BuildAreaContour(Area, Size);
  Crossings := nil;
  SetLength(Crossings, Length(Contour));
  MinY := Size;
  MaxY := 0;
  for Vertex in Contour do begin
    MinY := Min(MinY, Vertex.Y);
    MaxY := Max(MaxY, Vertex.Y);
  end;
  MinY := Max(0, MinY);
  MaxY := Min(Size, MaxY);
  if MinY >= MaxY then Exit(False);

  // Sample between vertex heights to avoid choosing a point on a horizontal edge.
  MidY := (MinY + MaxY) / 2;
  Lo := MinY;
  Hi := MaxY;
  for Vertex in Contour do
    if Vertex.Y <= MidY then Lo := Max(Lo, Vertex.Y)
    else Hi := Min(Hi, Vertex.Y);
  if FindInterval((Lo + Hi) / 2, Position) then Exit(True);

  Lo := MinY;
  while Lo < MaxY do begin
    Hi := MaxY;
    for Vertex in Contour do
      if Vertex.Y > Lo then Hi := Min(Hi, Vertex.Y);
    if FindInterval((Lo + Hi) / 2, Position) then Exit(True);
    Lo := Hi;
  end;
  Result := False;
end;

procedure RasterArea(var Samples: TSampleBuffer; ASize: Integer; Area: TGfxArea);
var
  Contour: TContour;
  Bounds: TBounds;
  FillStart, FillEnd: TGfxPosition;
  Source: TPremultiplied;
  Toggles: array of Boolean;
  MinX, MinY, MaxX, MaxY, Crossing, PY, FillDX, FillDY, AxisSquared, Percent, DX, DY: Double;
  I, J, X, Y: Integer;
  Inside: Boolean;
  Gradient: TGfxGradient;
  Kind: TGfxFillKind;
begin
  Source := Premultiply(Area.Fill.Color);
  Kind := Area.FillKind;
  FillStart := GfxPosition(0, 0);
  FillDX := 0;
  FillDY := 0;
  AxisSquared := 0;
  if Kind <> gfkSolid then begin
    Gradient := Area.FillGradient;
    FillStart := ToSample(Area.Layer.RequirePoint(Area.FillStartId).Position, ASize);
    FillEnd := ToSample(Area.Layer.RequirePoint(Area.FillEndId).Position, ASize);
    FillDX := FillEnd.X - FillStart.X;
    FillDY := FillEnd.Y - FillStart.Y;
    AxisSquared := Sqr(FillDX) + Sqr(FillDY);
    // Dragging or transforming points can make both handles coincide.
    if AxisSquared = 0 then Source := Premultiply(Gradient[0].Color);
  end;
  if (AxisSquared = 0) and (Source.A = 0) then Exit;
  Contour := BuildAreaContour(Area, ASize);
  MinX := ASize;
  MinY := ASize;
  MaxX := 0;
  MaxY := 0;
  for I := 0 to High(Contour) do begin
    MinX := Min(MinX, Contour[I].X);
    MinY := Min(MinY, Contour[I].Y);
    MaxX := Max(MaxX, Contour[I].X);
    MaxY := Max(MaxY, Contour[I].Y);
  end;
  Bounds := SampleBounds(MinX, MinY, MaxX, MaxY, ASize);
  if (Bounds.Right < Bounds.Left) or (Bounds.Bottom < Bounds.Top) then Exit;
  Toggles := nil;
  SetLength(Toggles, Bounds.Right - Bounds.Left + 1);
  for Y := Bounds.Top to Bounds.Bottom do begin
    PY := Y + 0.5;
    FillChar(Toggles[0], Length(Toggles) * SizeOf(Boolean), 0);
    J := High(Contour);
    for I := 0 to High(Contour) do begin
      if TryContourCrossing(Contour[I], Contour[J], PY, Crossing) then begin
        if Crossing > Bounds.Left + 0.5 then begin
          // The last sample strictly left of the crossing toggles the fill.
          X := Ceil(Min(Bounds.Right + 1.5, Crossing) - 0.5) - 1 - Bounds.Left;
          Toggles[X] := not Toggles[X];
        end;
      end;
      J := I;
    end;
    Inside := False;
    for X := Bounds.Right downto Bounds.Left do begin
      Inside := Inside xor Toggles[X - Bounds.Left];
      if Inside then begin
        if AxisSquared > 0 then begin
          DX := X + 0.5 - FillStart.X;
          DY := PY - FillStart.Y;
          if Kind = gfkRadial then
            Percent := 100 * Sqrt(Min(1, (Sqr(DX) + Sqr(DY)) / AxisSquared))
          else
            Percent := 100 * ((DX * FillDX + DY * FillDY) / AxisSquared);
          Source := Premultiply(GfxGradientColor(Gradient, Percent));
        end;
        Over(Samples[Y * ASize + X], Source);
      end;
    end;
  end;
end;

function TryArcCenter(const A, B, Control: TGfxPosition;
  out Center: TGfxPosition; out ControlSide: Double): Boolean;
const
  RelativeAreaTolerance = 1e-8;
var
  BX, BY, CX, CY, BLengthSquared, CLengthSquared, ScaleSquared: Double;
begin
  BX := B.X - A.X;
  BY := B.Y - A.Y;
  CX := Control.X - A.X;
  CY := Control.Y - A.Y;
  BLengthSquared := Sqr(BX) + Sqr(BY);
  CLengthSquared := Sqr(CX) + Sqr(CY);
  ScaleSquared := Max(Max(BLengthSquared, CLengthSquared),
    Sqr(BX - CX) + Sqr(BY - CY));
  ControlSide := BX * CY - BY * CX;
  Result := Abs(ControlSide) > RelativeAreaTolerance * ScaleSquared;
  if Result then
    Center := GfxPosition(A.X + (BLengthSquared * CY - CLengthSquared * BY) / (2 * ControlSide),
      A.Y + (BX * CLengthSquared - CX * BLengthSquared) / (2 * ControlSide));
end;

function StrokeSample(const AGradient: TGfxGradient; const Solid: TPremultiplied;
  Normal, Radius: Double): TPremultiplied;
begin
  if Length(AGradient) = 0 then Exit(Solid);
  Result := Premultiply(GfxGradientColor(AGradient, 50 * (1 + Normal / Radius)));
end;

function BuildStrokeJoins(ALayer: TGfxLayer; ASize: Integer): TStrokeJoins;
const
  NoNeighbor = -1;
  Ambiguous = -2;
  MiterLimit = 4.0;
var
  Neighbors: array of Integer;
  I, J, Previous, Next, A, B: Integer;
  Area: TGfxArea;
  Edge: TGfxBoundaryEdge;
  S, T: TGfxSegment;
  U, V, Split, Bevel: TGfxPosition;
  SplitLength, BevelLength, Radius, Extent, Offset: Double;

  function EndpointIndex(const AEdge: TGfxBoundaryEdge; PointId: TGfxId): Integer;
  var
    K: Integer;
  begin
    if AEdge.SegmentId <> GfxNoId then
      for K := 0 to ALayer.SegmentCount - 1 do
        if ALayer.Segments[K].Id = AEdge.SegmentId then begin
          if ALayer.Segments[K].PointAId = PointId then Exit(2 * K);
          Exit(2 * K + 1);
        end;
    Result := NoNeighbor;
  end;

  procedure RegisterNeighbor(FromIndex, ToIndex: Integer);
  begin
    if Neighbors[FromIndex] = NoNeighbor then Neighbors[FromIndex] := ToIndex
    else if Neighbors[FromIndex] <> ToIndex then Neighbors[FromIndex] := Ambiguous;
  end;

  function Eligible(Segment: TGfxSegment): Boolean;
  begin
    Result := (Segment.Kind = gskLine) and (Segment.Wave.Amplitude = 0) and
      (Segment.Stroke.Width > 0) and
      ((Segment.Stroke.Color.A > 0) or (Length(Segment.StrokeGradient) > 0));
  end;

  function Outgoing(Segment: TGfxSegment; Index: Integer; out V: TGfxPosition): Boolean;
  var
    P, Q: TGfxPosition;
    L: Double;
  begin
    P := Segment.PointA.Position;
    Q := Segment.PointB.Position;
    V := GfxPosition(Q.X - P.X, P.Y - Q.Y);
    L := Hypot(V.X, V.Y);
    Result := L > 0;
    if not Result then Exit;
    if Odd(Index) then L := -L;
    V := GfxPosition(V.X / L, V.Y / L);
  end;

begin
  Result := nil;
  Neighbors := nil;
  SetLength(Result, 2 * ALayer.SegmentCount);
  SetLength(Neighbors, Length(Result));
  for I := 0 to High(Neighbors) do Neighbors[I] := NoNeighbor;
  for I := 0 to ALayer.AreaCount - 1 do begin
    Area := ALayer.Areas[I];
    Previous := Area.BoundaryCount - 1;
    for Next := 0 to Area.BoundaryCount - 1 do begin
      Edge := Area.Boundary[Next];
      A := EndpointIndex(Area.Boundary[Previous], GfxEdgeStartId(Edge));
      B := EndpointIndex(Edge, GfxEdgeStartId(Edge));
      if (A >= 0) and (B >= 0) and (A div 2 <> B div 2) then begin
        RegisterNeighbor(A, B);
        RegisterNeighbor(B, A);
      end;
      Previous := Next;
    end;
  end;
  for I := 0 to High(Neighbors) do begin
    J := Neighbors[I];
    if (J <= I) or (Neighbors[J] <> I) then Continue;
    S := ALayer.Segments[I div 2];
    T := ALayer.Segments[J div 2];
    if not Eligible(S) or not Eligible(T) or (S.Stroke.Width <> T.Stroke.Width) then Continue;
    if not Outgoing(S, I, U) or not Outgoing(T, J, V) then Continue;
    Split := GfxPosition(U.X - V.X, U.Y - V.Y);
    SplitLength := Hypot(Split.X, Split.Y);
    if SplitLength < 1e-8 then Continue; // A reversal has no unique join.
    Radius := Min(S.Stroke.Width, 4.0) * (ASize / 2);
    Extent := 2 * Radius / SplitLength;
    Bevel := GfxPosition(0, 0);
    Offset := 0;
    if Extent > Radius * MiterLimit then begin
      Bevel := GfxPosition(-U.X - V.X, -U.Y - V.Y);
      BevelLength := Hypot(Bevel.X, Bevel.Y);
      Bevel := GfxPosition(Bevel.X / BevelLength, Bevel.Y / BevelLength);
      Offset := Radius * SplitLength / 2;
      Extent := Radius;
    end;
    Result[I].Active := True;
    Result[I].Split := Split;
    Result[I].Bevel := Bevel;
    Result[I].BevelOffset := Offset;
    Result[I].Extent := Extent;
    Result[J] := Result[I];
    Result[J].OwnsSeam := True;
    Result[J].Split := GfxPosition(-Split.X, -Split.Y);
  end;
end;

procedure RasterJoinedLine(var Samples: TSampleBuffer; ASize: Integer;
  const A, B: TGfxPosition; Radius: Double; const Source: TPremultiplied;
  const Gradient: TGfxGradient; const JoinA, JoinB: TStrokeJoin);
var
  Bounds: TBounds;
  X, Y: Integer;
  Extent, DX, DY, L, PX, PY, QX, QY, Normal, Projection, RadiusSquared: Double;

  function OutsideEnd(const Join: TStrokeJoin; PX, PY, Along: Double): Boolean;
  var
    Side: Double;
  begin
    if not Join.Active then
      Exit((Along < 0) and (Sqr(PX) + Sqr(PY) > RadiusSquared));
    // Both strips meet on the angle bisector without blending the seam twice.
    Side := PX * Join.Split.X + PY * Join.Split.Y;
    Result := (Side < 0) or ((Side = 0) and not Join.OwnsSeam) or
      (PX * Join.Bevel.X + PY * Join.Bevel.Y > Join.BevelOffset);
  end;

begin
  Extent := Max(Radius, Max(JoinA.Extent, JoinB.Extent));
  Bounds := SampleBounds(Min(A.X, B.X) - Extent, Min(A.Y, B.Y) - Extent,
    Max(A.X, B.X) + Extent, Max(A.Y, B.Y) + Extent, ASize);
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  L := Hypot(DX, DY);
  DX := DX / L;
  DY := DY / L;
  RadiusSquared := Sqr(Radius);
  for Y := Bounds.Top to Bounds.Bottom do
    for X := Bounds.Left to Bounds.Right do begin
      PX := X + 0.5 - A.X;
      PY := Y + 0.5 - A.Y;
      Normal := DY * PX - DX * PY;
      if Abs(Normal) > Radius then Continue;
      Projection := DX * PX + DY * PY;
      QX := X + 0.5 - B.X;
      QY := Y + 0.5 - B.Y;
      if OutsideEnd(JoinA, PX, PY, Projection) or
        OutsideEnd(JoinB, QX, QY, L - Projection) then Continue;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius));
    end;
end;

procedure RasterRoundStroke(var Samples: TSampleBuffer; ASize: Integer;
  const A, B, Center: TGfxPosition; CircleRadius, StrokeRadius, ControlSide: Double;
  IsArc: Boolean; const Source: TPremultiplied; const Gradient: TGfxGradient);
var
  Bounds: TBounds;
  X, Y: Integer;
  Extent, PX, PY, CX, CY, Distance, ChordX, ChordY, CenterSide,
    StrokeSquared, Normal: Double;
  OnArc: Boolean;
begin
  Extent := CircleRadius + StrokeRadius;
  Bounds := SampleBounds(Center.X - Extent, Center.Y - Extent,
    Center.X + Extent, Center.Y + Extent, ASize);
  ChordX := B.X - A.X;
  ChordY := B.Y - A.Y;
  CenterSide := ChordX * (Center.Y - A.Y) - ChordY * (Center.X - A.X);
  StrokeSquared := Sqr(StrokeRadius);
  for Y := Bounds.Top to Bounds.Bottom do
    for X := Bounds.Left to Bounds.Right do begin
      PX := X + 0.5;
      PY := Y + 0.5;
      CX := PX - Center.X;
      CY := PY - Center.Y;
      Distance := Sqrt(Sqr(CX) + Sqr(CY));
      OnArc := True;
      // The radial projection must lie on the control point's side of chord AB.
      if IsArc and (Distance > 0) then
        OnArc := (CenterSide * Distance + CircleRadius *
          (ChordX * CY - ChordY * CX)) * ControlSide >= 0;
      if OnArc then begin
        if Abs(Distance - CircleRadius) > StrokeRadius then Continue;
      end
      else if (Sqr(PX - A.X) + Sqr(PY - A.Y) > StrokeSquared) and
        (Sqr(PX - B.X) + Sqr(PY - B.Y) > StrokeSquared) then Continue;
      Normal := CircleRadius - Distance;
      if IsArc and (ControlSide < 0) then Normal := -Normal;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, StrokeRadius));
    end;
end;

function ChordDistanceSquared(PX, PY, DX, DY, LengthSquared: Double): Double; inline;
var
  Projection: Double;
begin
  Projection := 0;
  if LengthSquared > 0 then
    Projection := EnsureRange((PX * DX + PY * DY) / LengthSquared, 0.0, 1.0);
  Result := Sqr(PX - Projection * DX) + Sqr(PY - Projection * DY);
end;

procedure RasterLineStroke(var Samples: TSampleBuffer; ASize: Integer;
  const A, B: TGfxPosition; Radius: Double; const Source: TPremultiplied;
  const Gradient: TGfxGradient; AMask: PStrokeMask);
var
  Bounds: TBounds;
  DX, DY, LengthSquared, RadiusSquared, InverseLength, PX, PY, Distance, Normal: Double;
  X, Y, Index: Integer;
begin
  Bounds := SampleBounds(Min(A.X, B.X) - Radius, Min(A.Y, B.Y) - Radius,
    Max(A.X, B.X) + Radius, Max(A.Y, B.Y) + Radius, ASize);
  DX := B.X - A.X;
  DY := B.Y - A.Y;
  LengthSquared := Sqr(DX) + Sqr(DY);
  InverseLength := 0;
  if (Length(Gradient) > 0) and (LengthSquared > 0) then
    InverseLength := 1 / Sqrt(LengthSquared);
  RadiusSquared := Sqr(Radius);
  for Y := Bounds.Top to Bounds.Bottom do
    for X := Bounds.Left to Bounds.Right do begin
      PX := X + 0.5 - A.X;
      PY := Y + 0.5 - A.Y;
      Distance := ChordDistanceSquared(PX, PY, DX, DY, LengthSquared);
      if Distance > RadiusSquared then Continue;
      Normal := (DY * PX - DX * PY) * InverseLength;
      if AMask = nil then
        Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius))
      else begin
        Index := (Y - AMask^.Bounds.Top) * AMask^.Stride + X - AMask^.Bounds.Left;
        if (Length(Gradient) > 0) and (not AMask^.Covered[Index] or
          (Distance < AMask^.Nearest[Index].DistanceSquared)) then begin
          AMask^.Nearest[Index].DistanceSquared := Distance;
          AMask^.Nearest[Index].Normal := Normal;
        end;
        AMask^.Covered[Index] := True;
      end;
    end;
end;

procedure AppendBezier(var Contour: TContour; var Count: Integer;
  const A, C1, C2, B: TGfxPosition);
const
  FlatnessSquared = 0.125 * 0.125;

  function Midpoint(const P, Q: TGfxPosition): TGfxPosition;
  begin
    Result := GfxPosition((P.X + Q.X) * 0.5, (P.Y + Q.Y) * 0.5);
  end;

  procedure Subdivide(const P, U, V, Q: TGfxPosition);
  var
    PU, UV, VQ, LeftControl, RightControl, Middle: TGfxPosition;
    DX, DY, LengthSquared: Double;
  begin
    DX := Q.X - P.X;
    DY := Q.Y - P.Y;
    LengthSquared := Sqr(DX) + Sqr(DY);
    if (ChordDistanceSquared(U.X - P.X, U.Y - P.Y, DX, DY, LengthSquared) <= FlatnessSquared) and
      (ChordDistanceSquared(V.X - P.X, V.Y - P.Y, DX, DY, LengthSquared) <= FlatnessSquared) then begin
      AppendContourPoint(Contour, Count, P);
      Exit;
    end;
    PU := Midpoint(P, U);
    UV := Midpoint(U, V);
    VQ := Midpoint(V, Q);
    LeftControl := Midpoint(PU, UV);
    RightControl := Midpoint(UV, VQ);
    Middle := Midpoint(LeftControl, RightControl);
    Subdivide(P, PU, LeftControl, Middle);
    Subdivide(Middle, RightControl, VQ, Q);
  end;

begin
  Subdivide(A, C1, C2, B);
end;

procedure RasterPathStroke(var Samples: TSampleBuffer; ASize: Integer;
  const Chords: TContour; Radius: Double; const Source: TPremultiplied;
  const Gradient: TGfxGradient);
var
  Mask: TStrokeMask;
  I, X, Y, Index: Integer;
  MinX, MinY, MaxX, MaxY, Normal: Double;
begin
  MinX := Chords[0].X; MaxX := MinX;
  MinY := Chords[0].Y; MaxY := MinY;
  for I := 1 to High(Chords) do begin
    MinX := Min(MinX, Chords[I].X);
    MinY := Min(MinY, Chords[I].Y);
    MaxX := Max(MaxX, Chords[I].X);
    MaxY := Max(MaxY, Chords[I].Y);
  end;
  Mask.Bounds := SampleBounds(MinX - Radius, MinY - Radius,
    MaxX + Radius, MaxY + Radius, ASize);
  if (Mask.Bounds.Right < Mask.Bounds.Left) or
    (Mask.Bounds.Bottom < Mask.Bounds.Top) then Exit;
  Mask.Stride := Mask.Bounds.Right - Mask.Bounds.Left + 1;
  Mask.Covered := nil;
  SetLength(Mask.Covered, Mask.Stride * (Mask.Bounds.Bottom - Mask.Bounds.Top + 1));
  if Length(Gradient) > 0 then SetLength(Mask.Nearest, Length(Mask.Covered));
  for I := 1 to High(Chords) do
    RasterLineStroke(Samples, ASize, Chords[I - 1], Chords[I], Radius, Source, Gradient, @Mask);
  // Blend once per sample even where adjacent chords or the curve overlap.
  for Y := Mask.Bounds.Top to Mask.Bounds.Bottom do
    for X := Mask.Bounds.Left to Mask.Bounds.Right do begin
      Index := (Y - Mask.Bounds.Top) * Mask.Stride + X - Mask.Bounds.Left;
      if not Mask.Covered[Index] then Continue;
      Normal := 0;
      if Length(Gradient) > 0 then Normal := Mask.Nearest[Index].Normal;
      Over(Samples[Y * ASize + X], StrokeSample(Gradient, Source, Normal, Radius));
    end;
end;

procedure RasterStroke(var Samples: TSampleBuffer; ASize: Integer;
  Segment: TGfxSegment; const JoinA, JoinB: TStrokeJoin);
var
  A, B, Center: TGfxPosition;
  Chords: TContour;
  Gradient: TGfxGradient;
  Count: Integer;
  Source: TPremultiplied;
  Radius, ControlSide: Double;
begin
  Source := Premultiply(Segment.Stroke.Color);
  Gradient := Segment.StrokeGradient;
  if ((Source.A = 0) and (Length(Gradient) = 0)) or (Segment.Stroke.Width = 0) then Exit;
  A := ToSample(Segment.PointA.Position, ASize);
  B := ToSample(Segment.PointB.Position, ASize);
  Radius := Min(Segment.Stroke.Width, 4.0) * (ASize / 2);
  if Radius = 0 then Exit;
  if JoinA.Active or JoinB.Active then begin
    RasterJoinedLine(Samples, ASize, A, B, Radius, Source, Gradient, JoinA, JoinB);
    Exit;
  end;
  Chords := MakeWavePath(Segment, ASize);
  if Length(Chords) > 0 then begin
    RasterPathStroke(Samples, ASize, Chords, Radius, Source, Gradient);
    Exit;
  end;
  if Segment.Kind = gskBezier then begin
    Chords := nil;
    Count := 0;
    AppendBezier(Chords, Count, A, ToSample(Segment.ControlPoint.Position, ASize),
      ToSample(Segment.ControlPoint2.Position, ASize), B);
    AppendContourPoint(Chords, Count, B);
    SetLength(Chords, Count);
    RasterPathStroke(Samples, ASize, Chords, Radius, Source, Gradient);
    Exit;
  end;
  if Segment.Kind = gskCircle then begin
    RasterRoundStroke(Samples, ASize, A, B, A, Hypot(B.X - A.X, B.Y - A.Y),
      Radius, 0, False, Source, Gradient);
    Exit;
  end;
  if (Segment.Kind = gskArc) and TryArcCenter(A, B,
    ToSample(Segment.ControlPoint.Position, ASize), Center, ControlSide) then begin
    RasterRoundStroke(Samples, ASize, A, B, Center,
      Hypot(A.X - Center.X, A.Y - Center.Y), Radius, ControlSide, True, Source, Gradient);
    Exit;
  end;
  RasterLineStroke(Samples, ASize, A, B, Radius, Source, Gradient, nil);
end;

procedure CompositeLayer(var Dest: TSampleBuffer; ASize: Integer;
  ALayer: TGfxLayer);
const
  SampleFactors: array[TGfxAntialiasing] of Integer = (1, 2, 4, 8);
var
  Samples: TSampleBuffer;
  Joins: TStrokeJoins;
  Pixel, Sample: TPremultiplied;
  I, X, Y, SX, SY, Factor, SampleSize: Integer;
  Weight: Single;
begin
  Factor := SampleFactors[ALayer.Antialiasing];
  SampleSize := ASize * Factor;
  Weight := 1 / Sqr(Factor);
  Samples := nil;
  SetLength(Samples, Sqr(SampleSize));
  for I := 0 to ALayer.AreaCount - 1 do RasterArea(Samples, SampleSize, ALayer.Areas[I]);
  Joins := BuildStrokeJoins(ALayer, SampleSize);
  for I := 0 to ALayer.SegmentCount - 1 do
    RasterStroke(Samples, SampleSize, ALayer.Segments[I], Joins[2 * I], Joins[2 * I + 1]);
  for Y := 0 to ASize - 1 do
    for X := 0 to ASize - 1 do begin
      Pixel := Default(TPremultiplied);
      for SY := 0 to Factor - 1 do
        for SX := 0 to Factor - 1 do begin
          Sample := Samples[(Y * Factor + SY) * SampleSize + X * Factor + SX];
          Pixel.R := Pixel.R + Sample.R * Weight;
          Pixel.G := Pixel.G + Sample.G * Weight;
          Pixel.B := Pixel.B + Sample.B * Weight;
          Pixel.A := Pixel.A + Sample.A * Weight;
        end;
      Over(Dest[Y * ASize + X], Pixel);
    end;
end;

function RenderGfxDocument(ADocument: TGfxDocument): TGfxPixels;
var
  Pixels: TSampleBuffer;
  I, Size: Integer;
  P: TPremultiplied;
begin
  Size := ADocument.ImageSize;
  Pixels := nil;
  SetLength(Pixels, Sqr(Size));
  for I := 0 to ADocument.LayerCount - 1 do
    if ADocument.Layers[I].Visible then
      CompositeLayer(Pixels, Size, ADocument.Layers[I]);
  Result := nil;
  SetLength(Result, Length(Pixels));
  for I := 0 to High(Pixels) do begin
    P := Pixels[I];
    if Round(P.A * 255) > 0 then
      Result[I] := GfxColor(Round(P.R / P.A), Round(P.G / P.A),
        Round(P.B / P.A), Round(P.A * 255));
  end;
end;

end.
