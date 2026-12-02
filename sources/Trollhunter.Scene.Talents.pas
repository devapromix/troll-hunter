unit Trollhunter.Scene.Talents;

interface

uses
  Trollhunter.Types,
  Trollhunter.Talent,
  Trollhunter.Scenes;

type
  TSceneTalents = class(TScene)
  private
    FTalent: UInt;
    function AvailableCount: UInt;
  public
    property Talent: UInt read FTalent write FTalent;
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

implementation

uses
  Math,
  SysUtils,
  BearLibTerminal,
  Trollhunter.Game,
  Trollhunter.Player,
  Trollhunter.Player.Name,
  Trollhunter.Attribute,
  Trollhunter.UI.Log,
  Trollhunter.Terminal,
  Trollhunter.UI;

procedure TSceneTalents.Render;
var
  V: UInt;
  T: TTalentEnum;
  IsMenu: boolean;

  procedure Add(const S, H: string; F: boolean = True); overload;
  var
    C: char;
  begin
    C := Chr(V + Ord('A'));
    Terminal.Print(1, Y, UI.KeyToStr(C, F));
    if IsMenu and (V = Self.FTalent) then
      Terminal.ForegroundColor(clYellow)
    else
      Terminal.ForegroundColor(clWhite);
    Terminal.Print(5, Y, S);
    Terminal.ForegroundColor(clGray);
    Terminal.Print(30, Y, H);
    Inc(Y);
    Inc(V);
  end;

begin
  if (Player.Talents.Points > 0) then
    UI.Title(Format('Choose a talent (%d points)', [Player.Talents.Points]))
  else
    UI.Title('Talents (0 points)');

  IsMenu := (not Mode.Game) and (Player.Talents.Points > 0);

  V := 0;
  Y := 2;
  if IsMenu then
    UI.FromAToZ
  else
    UI.FromAToZ(ItemMax);

  Terminal.ForegroundColor(clGray);
  for T := Succ(Low(TTalentEnum)) to High(TTalentEnum) do
    if Player.Talents.IsAvailable(T) then
      Add(Player.Talents.GetLevelName(T, Player.Talents.NextLevel(T)),
        Player.Talents.GetDescription(T), (Player.Talents.Points > 0));

  if Mode.Game then
    MsgLog.Render(2, True);

  if (Player.Talents.Points > 0) then
  begin
    AddKey('A-Z', 'Select a talent');
    if Mode.Game then
      AddKey('Space', 'Show Learned Talents');
    if IsMenu then
    begin
      AddKey('Enter', 'Confirm');
      AddKey('Esc', 'Back', True);
    end
    else
      AddKey('Esc', 'Close', 'Back', True);
  end
  else
  begin
    AddKey('Space', 'Show Learned Talents');
    AddKey('Esc', 'Close', 'Back', True);
  end;
end;

function TSceneTalents.AvailableCount: UInt;
var
  T: TTalentEnum;
begin
  Result := 0;
  for T := Succ(Low(TTalentEnum)) to High(TTalentEnum) do
    if Player.Talents.IsAvailable(T) then
      Inc(Result);
end;

procedure TSceneTalents.Update(var Key: UInt);
var
  K: UInt;
begin
  case Key of
    TK_ESCAPE:
    begin
      if not Mode.Game then
        Player.Talents.Clear;
      Scenes.GoBack;
    end;
    TK_SPACE:
      if Mode.Game then
        Scenes.SetScene(scLearnedTalents);
    TK_A .. TK_Z:
    begin
      if (Player.Talents.Points > 0) then
      begin
        K := Key - TK_A;
        if K >= Self.AvailableCount then
          Exit;
        if Mode.Game then
          Player.Talents.DoTalent(K)
        else
          Self.Talent := K;
      end;
    end;
    TK_ENTER, TK_KP_ENTER:
      if (Player.Talents.Points > 0) and not Mode.Game then
      begin
        Player.Name := GetRandomPlayerName();
        Scenes.SetScene(scName);
      end;
    TK_BACKSPACE:
      if (Player.Talents.Points > 0) and not Mode.Game and Mode.Wizard and
        (Self.AvailableCount > 0) then
        Self.Talent := Math.RandomRange(0, Self.AvailableCount);
  end;
end;

end.
