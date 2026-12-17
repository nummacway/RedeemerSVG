unit Kollegah;

interface

uses
  RedeemerAffineGeometry, Windows, Graphics, Sysutils;

type
  TPoints = packed array of tagPOINT;

procedure Bosstransformation(const SourcehDC: HDC; const TargethDC: array of HDC; const Transformation: TAffineTransformation; const StrokeFirst: Boolean);

implementation

procedure Bosstransformation(const SourcehDC: HDC; const TargethDC: array of HDC; const Transformation: TAffineTransformation; const StrokeFirst: Boolean);
var
  Points: TPoints;
  Types: TBytes;
  Count: Integer;
  DC: HDC;
  j: Integer;
begin
  Count := GetPath(SourcehDC, nil, nil, 0);
  SetLength(Points, Count);
  SetLength(Types, Count);
  GetPath(SourcehDC, {$IF CompilerVersion >= 30.0}@{$IFEND}Points[0], {$IF CompilerVersion >= 30.0}@{$IFEND}Types[0], Count);

  for j := Low(Types) to Count - 1 do
  Points[j] := AffineTransformation(Transformation, Points[j]);
  for DC in TargethDC do
  begin
    AbortPath(DC);
    if StrokeFirst then
    PolyDraw(DC, Points[0], Types[0], Count);
    BeginPath(DC);
    PolyDraw(DC, Points[0], Types[0], Count);
    EndPath(DC);
    FillPath(DC);
    // Zeichne die Linie einzeln (statt mit StrokeAndFillPath), da ohne aktiven Pfad auch Sprünge funktionieren
    if not StrokeFirst then
    PolyDraw(DC, Points[0], Types[0], Count);
  end;
end;

end.
