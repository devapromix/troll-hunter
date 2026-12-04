unit Trollhunter.Map.Village;

interface

uses
  Trollhunter.Types,
  Trollhunter.Map;

procedure GenerateVillage(AMap: TMap; AX, AY: UInt; AZ: TMapEnum);
procedure GenerateCellar(AMap: TMap; AZ: TMapEnum);

implementation

uses
  SysUtils,
  Math,
  Types,
  Trollhunter.Player,
  Trollhunter.Mob,
  Trollhunter.Game,
  Trollhunter.Map.House;

var
  BNPC: array [0 .. 6] of boolean;
  CellarPos: TPoint;

procedure AddFrame(AMap: TMap; AX, AY, AW, AH: UInt; AZ: TMapEnum;
  ABaseTileEnum: TTileEnum);
var
  LX, LY: UInt;
  LPX, LPY: UInt;
begin
  LPX := AX - (AW div 2);
  LPY := AY - (AH div 2);
  for LX := LPX to LPX + AW do
    for LY := LPY to LPY + AH do
      if not (((LX > LPX) and (LX < (LPX + AW))) and ((LY > LPY) and (LY < (LPY + AH))))
      then
        AMap.SetTileEnum(LX, LY, AZ, ABaseTileEnum);
end;

procedure AddRect(AMap: TMap; AX, AY, AW, AH: UInt; AZ: TMapEnum;
  AFloorTileEnum, AWallTileEnum: TTileEnum; AIsFog: boolean = False);
var
  LX, LY: UInt;
  LPX, LPY: UInt;
begin
  LPX := AX - (AW div 2);
  LPY := AY - (AH div 2);
  for LX := LPX to LPX + AW do
    for LY := LPY to LPY + AH do
    begin
      if AIsFog then
        AMap.SetFog(LX, LY, False);
      if (((LX > LPX) and (LX < (LPX + AW))) and ((LY > LPY) and (LY < (LPY + AH))))
      then
        AMap.SetTileEnum(LX, LY, AZ, AFloorTileEnum)
      else
        AMap.SetTileEnum(LX, LY, AZ, AWallTileEnum);
    end;
end;

procedure AddNPC(AMap: TMap; AX, AY: UInt; AZ: TMapEnum);
var
  LIndex, LX, LY, LArcaneX, LArcaneY: Int;
begin
  repeat
    LIndex := Math.RandomRange(0, 7);
  until not BNPC[LIndex];

  // Place the main NPC on a random walkable tile inside the house.
  repeat
    LX := Int(AX) + Math.RandomRange(-4, 5);
    LY := Int(AY) + Math.RandomRange(-4, 5);
  until AMap.GetTileEnum(LX, LY, AZ) = teWoodenFloor;

  Mobs.Add(AMap.Current, LX, LY, fcNPC,
    Ord(mbEldan_2the_magic_trader3) + LIndex);
  BNPC[LIndex] := True;

  if (LIndex = 0) then
  begin
    repeat
      LArcaneX := Int(AX) + Math.RandomRange(-4, 5);
      LArcaneY := Int(AY) + Math.RandomRange(-4, 5);
    until (AMap.GetTileEnum(LArcaneX, LArcaneY, AZ) = teWoodenFloor) and
      ((LArcaneX <> LX) or (LArcaneY <> LY));
    Mobs.Add(AMap.Current, LArcaneX, LArcaneY, fcNPC,
      Ord(mbArno_2the_arcane_trader3));
  end;
end;

procedure AddCellarNPC(AMap: TMap; AZ: TMapEnum; AMob: TMobEnum);
var
  LX, LY: UInt;
begin
  repeat
    LX := CellarPos.X + Math.RandomRange(0, 3) - 1;
    LY := CellarPos.Y + Math.RandomRange(0, 3) - 1;
  until (AMap.GetTileEnum(LX, LY, AZ) = teWoodenFloor) and
    ((LX <> CellarPos.X) or (LY <> CellarPos.Y));
  Mobs.Add(AZ, LX, LY, fcNPC, Ord(AMob));
end;

type
  TVillageType = (vtA, vtB, vtC);

procedure GenerateVillageLayout(AMap: TMap; AX, AY: UInt; AZ: TMapEnum;
  AType: TVillageType);
var
  I, J, T, X, Y, LPX, LPY: UInt;
  LHasHouseDoor: boolean;
  LEmptyPlot, LRotation: UInt;
  LPlot, LStashPos: TPoint;
  LHP: array [0 .. 7] of boolean;
  LHouseCount: UInt;
  LHousePos: array [0 .. 7] of TPoint;
const
  CVillageRadius = 22;
  CCutEdge = 8;
  CGateLaneOffset = 7;
  CHouse: array [0 .. 7] of TPoint = (
    (X: -15; Y: -15; ),
    (X: 15; Y: -15; ),
    (X: -15; Y: 15; ),
    (X: 15; Y: 15; ),
    (X: 0; Y: 15; ),
    (X: -15; Y: 0; ),
    (X: 15; Y: 0; ),
    (X: 0; Y: -15; )
    );

  CTwoCutHouse: array [0 .. 7] of TPoint = (
    (X: 0; Y: -7; ),
    (X: 0; Y: 0; ),
    (X: 15; Y: 0; ),
    (X: -15; Y: 0; ),
    (X: 0; Y: -17; ),
    (X: -15; Y: 15; ),
    (X: 15; Y: 15; ),
    (X: 0; Y: 15; )
    );
  CTwoCutGateSide: array [0 .. 3] of UInt = (7, 6, 4, 5);
  CWingHalfWidth = 11;

  function RotateOffset(DX, DY: Int): TPoint;
  begin
    case LRotation of
      1: Result := Point(-DY, DX);
      2: Result := Point(-DX, -DY);
      3: Result := Point(DY, -DX);
    else
      Result := Point(DX, DY);
    end;
  end;

  procedure AddStash(AX, AY: UInt);
  begin
    LStashPos := Point(AX, AY);
  end;

  procedure AddGate(AX, AY: UInt; SX, SY: shortint);
  begin
    AMap.SetTileEnum(AX + SX, AY + SY, AZ, teGate);
    if (SX = 0) then
    begin
      AMap.SetTileEnum(AX + 1, AY + SY, AZ, teGate);
      AMap.SetTileEnum(AX - 1, AY + SY, AZ, teGate);
    end;
    if (SY = 0) then
    begin
      AMap.SetTileEnum(AX + SX, AY + 1, AZ, teGate);
      AMap.SetTileEnum(AX + SX, AY - 1, AZ, teGate);
    end;
  end;

  procedure BuildCutCorner(ACorner: UInt; AHorizontalGate: boolean);
  var
    DX, DY, SX, SY, TX, TY: Int;
    GateX, GateY: UInt;
    Tile: TTileEnum;
  begin
    SX := -Sign(CHouse[ACorner].X);
    SY := -Sign(CHouse[ACorner].Y);
    for DX := -CVillageRadius to CVillageRadius do
      for DY := -CVillageRadius to CVillageRadius do
      begin
        TX := DX * SX;
        TY := DY * SY;
        if (TX > CCutEdge) and (TY > CCutEdge) then
          Continue;
        if (Abs(DX) = CVillageRadius) or (Abs(DY) = CVillageRadius) or
          ((TX = CCutEdge) and (TY >= CCutEdge)) or
          ((TY = CCutEdge) and (TX >= CCutEdge)) then
          Tile := teStoneWall
        else
          Tile := teStoneFloor;
        AMap.SetTileEnum(Int(AX) + DX, Int(AY) + DY, AZ, Tile);
        AMap.SetFog(Int(AX) + DX, Int(AY) + DY, False);
      end;

    if AHorizontalGate then
    begin
      if SY < 0 then
        J := 4
      else
        J := 7;
      GateX := Int(AX) - CGateLaneOffset * SX;
      AddGate(GateX, AY, 0, CVillageRadius * SY);
      GateY := Int(AY) + (CVillageRadius + 1) * SY;
      for DX := -1 to 1 do
        AMap.SetTileEnum(Int(GateX) + DX, GateY, AZ, teDefaultFloor);
    end
    else
    begin
      if SX < 0 then
        J := 6
      else
        J := 5;
      GateY := Int(AY) - CGateLaneOffset * SY;
      AddGate(AX, GateY, CVillageRadius * SX, 0);
      GateX := Int(AX) + (CVillageRadius + 1) * SX;
      for DY := -1 to 1 do
        AMap.SetTileEnum(GateX, Int(GateY) + DY, AZ, teDefaultFloor);
    end;
    AddStash(AX + 3, AY);
  end;

  procedure BuildTwoCutCorners;
  var
    DX, DY: Int;
    Pos: TPoint;
    Tile: TTileEnum;
  begin
    LRotation := Random(4);
    J := CTwoCutGateSide[LRotation];
    for DX := -CVillageRadius to CVillageRadius do
      for DY := -CVillageRadius to CVillageRadius + 1 do
      begin
        if DY > CVillageRadius then
        begin
          if Abs(DX - CGateLaneOffset) > 1 then
            Continue;
          Tile := teDefaultFloor;
        end
        else if DY < -CCutEdge then
        begin
          if Abs(DX) > CWingHalfWidth then
            Continue;
          if (Abs(DX) = CWingHalfWidth) or (DY = -CVillageRadius) then
            Tile := teStoneWall
          else
            Tile := teStoneFloor;
        end
        else if (DY = CVillageRadius) and (Abs(DX - CGateLaneOffset) <= 1) then
          Tile := teGate
        else if (Abs(DX) = CVillageRadius) or (DY = CVillageRadius) or
          ((DY = -CCutEdge) and (Abs(DX) >= CWingHalfWidth)) then
          Tile := teStoneWall
        else
          Tile := teStoneFloor;

        Pos := RotateOffset(DX, DY);
        AMap.SetTileEnum(Int(AX) + Pos.X, Int(AY) + Pos.Y, AZ, Tile);
        AMap.SetFog(Int(AX) + Pos.X, Int(AY) + Pos.Y, False);
      end;
    Pos := RotateOffset(3, 0);
    AddStash(Int(AX) + Pos.X, Int(AY) + Pos.Y);
  end;

begin
  for I := 0 to 6 do
    BNPC[I] := False;
  Game.Log(Format('Village: %dx%d', [AX, AY]));
  Player.X := AX;
  Player.Y := AY;

  if AType = vtC then
  begin
    LEmptyPlot := 1;
    BuildTwoCutCorners;
  end
  else if AType = vtB then
  begin
    LEmptyPlot := RandomRange(0, 4);
    BuildCutCorner(LEmptyPlot, (LEmptyPlot mod 2) = 0);
  end
  else
  begin
    AddFrame(AMap, AX, AY, 2 * (CVillageRadius + 1), 2 * (CVillageRadius + 1),
      AZ, teDefaultFloor);
    AddRect(AMap, AX, AY, 2 * CVillageRadius, 2 * CVillageRadius, AZ,
      teStoneFloor, teStoneWall, True);
    // Add gate and stash
    J := Math.RandomRange(4, 8);
    case J of
      4:
      begin
        AddGate(AX, AY, 0, -CVillageRadius);
        AddStash(AX + (RandomRange(1, 4) - 2), AY + 3);
      end;
      5:
      begin
        AddGate(AX, AY, CVillageRadius, 0);
        AddStash(AX - 3, AY + (RandomRange(1, 4) - 2));
      end;
      6:
      begin
        AddGate(AX, AY, -CVillageRadius, 0);
        AddStash(AX + 3, AY + (RandomRange(1, 4) - 2));
      end;
      7:
      begin
        AddGate(AX, AY, 0, CVillageRadius);
        AddStash(AX + (RandomRange(1, 4) - 2), AY - 3);
      end;
    end;
    LPX := AX - CHouse[J].X;
    LPY := AY - CHouse[J].Y;
    AddRect(AMap, LPX, LPY, 10, 10, AZ, teStoneFloor, teStoneFloor);
    LEmptyPlot := J;
  end;

  for I := 0 to High(CHouse) do
    LHP[I] := I = LEmptyPlot;
  // Add houses
  T := 0;
  LHouseCount := 0;
  while (T < High(CHouse)) do
  begin
    I := Math.RandomRange(0, 8);
    if AType = vtC then
      LPlot := RotateOffset(CTwoCutHouse[I].X, CTwoCutHouse[I].Y)
    else
      LPlot := Point(-CHouse[I].X, -CHouse[I].Y);
    X := Int(AX) + LPlot.X;
    Y := Int(AY) + LPlot.Y;
    if not LHP[I] then
    begin
      GenerateHouse(AMap, X, Y, AX, AY, AZ, J, I = (10 - J + 1),
        (J = 4) or (J = 7), LHasHouseDoor);
      if LHasHouseDoor then
        AddNPC(AMap, X, Y, AZ);
      LHousePos[LHouseCount].X := X;
      LHousePos[LHouseCount].Y := Y;
      Inc(LHouseCount);
      LHP[I] := True;
      Inc(T);
    end;
  end;
  // Reserve the spawn and place the stash after all houses are built.
  if AMap.GetTileEnum(AX, AY, AZ) <> teStoneFloor then
    raise Exception.Create('Village generation overwrote the player spawn.');
  if (LStashPos.X = Int(AX)) and (LStashPos.Y = Int(AY)) then
    raise Exception.Create('Village stash overlaps the player spawn.');
  if AMap.GetTileEnum(LStashPos.X, LStashPos.Y, AZ) <> teStoneFloor then
    raise Exception.Create('Village stash position is blocked.');
  AMap.SetTileEnum(LStashPos.X, LStashPos.Y, AZ, teStash);
  // Choose random house for cellar stairs
  if LHouseCount > 0 then
  begin
    I := Math.RandomRange(0, LHouseCount);
    CellarPos := LHousePos[I];
    repeat
      X := CellarPos.X + Math.RandomRange(0, 3) - 1;
      Y := CellarPos.Y + Math.RandomRange(0, 3) - 1;
    until (AMap.GetTileEnum(X, Y, AZ) = teWoodenFloor) and
      ((X <> CellarPos.X) or (Y <> CellarPos.Y));
    CellarPos := Point(X, Y);
    AMap.SetTileEnum(CellarPos.X, CellarPos.Y, AZ, teDnStoneStairs);
  end
  else
    CellarPos := Point(AX, AY);
end;

procedure GenerateVillage(AMap: TMap; AX, AY: UInt; AZ: TMapEnum);
begin
  case Random(4) of
    0: GenerateVillageLayout(AMap, AX, AY, AZ, vtA);
    1: GenerateVillageLayout(AMap, AX, AY, AZ, vtC);
  else
    GenerateVillageLayout(AMap, AX, AY, AZ, vtB);
  end;
end;

procedure GenerateCellar(AMap: TMap; AZ: TMapEnum);
var
  LW, LH: UInt;
begin
  LW := RandomRange(5, 7);
  LH := RandomRange(5, 7);
  AddRect(AMap, CellarPos.X, CellarPos.Y, LW, LH, AZ, teWoodenFloor,
    teMossyWall);
  AMap.SetTileEnum(CellarPos.X, CellarPos.Y, AZ, teUpStoneStairs);

  AddCellarNPC(AMap, AZ, mbGorn_2the_thief3);
  AddCellarNPC(AMap, AZ, mbFenn_2the_pawnbroker3);
end;

end.
