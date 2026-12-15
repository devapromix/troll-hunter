unit Trollhunter.Talent;

interface

uses
  Trollhunter.Types,
  Trollhunter.Effect,
  Trollhunter.Player.Classes,
  Trollhunter.Player.Races;

{ #todo : Grants an ability. }

const
  TalentMax = 30;
  TalentLevelStep = 5;

type
  TTalentEnum = (tlNone,
    tlStrong, tlDextrous, tlMage, tlTough, tlSword_Mastery, tlAxe_Training,
    tlPolearm_Dominance, tlMace_Crushing, tlStaff_Harmony, tlAffinity_with_Wands,
    tlDagger_Precision, tlBow_Archery, tlLong_Range, tlElven_Marksman,
    tlBodybuilding, tlMeditation, tlEnchant_Item, tlCareful, tlElven_Grace,
    tlIron_Skin, tlHardy, tlCharged, tlShadowcraft, tlAgility, tlAcrobatics,
    tlAlertness, tlEvasion, tlTreasure_Hunter, tlGold_Finder, tlSurvival,
    tlPoison_Mastery, tlArcane_Studies, tlCritical_Streak, tlVenomous_Ambush);

type
  TClassSet = set of TClassEnum;
  TRaceSet = set of TRaceEnum;

const
  AllClasses = [clWarrior .. clThief];
  AllRaces = [rcHuman .. rcDwarf];

type
  TTalentBase = record
    Level: UInt;
    MaxLevel: UInt;
    Effects: TEffects;
    Classes: TClassSet;
    Races: TRaceSet;
    Description: string;
  end;

const
  TalentBase: array [TTalentEnum] of TTalentBase = (
    // None
    (Level: 0; MaxLevel: 5; Effects: []; Classes: AllClasses; Races: AllRaces;
    Description: ''),

    // Strong
    (Level: 1; MaxLevel: 5; Effects: [efPrmAthletics];
    Classes: [clWarrior, clRanger, clThief]; Races: [rcHuman, rcDwarf];
    Description: 'Years of physical training have hardened your muscles'),

    // Dextrous
    (Level: 1; MaxLevel: 5; Effects: [efPrmDodge]; Classes: AllClasses; Races: AllRaces;
    Description: 'Quick reflexes let you slip past incoming blows'),

    // Mage
    (Level: 1; MaxLevel: 5; Effects: [efPrmConcentration]; Classes: [clMage];
    Races: AllRaces;
    Description: 'A focused, disciplined mind sharpens your Concentration'),

    // Tough
    (Level: 1; MaxLevel: 5; Effects: [efPrmToughness]; Classes: AllClasses;
    Races: AllRaces;
    Description: 'Your body has grown resilient, improving your Toughness'),

    // Sword Mastery
    (Level: 2; MaxLevel: 5; Effects: [efPrmBlade]; Classes: [clWarrior]; Races: AllRaces;
    Description: 'Countless hours with the blade have sharpened your skill with swords'),

    // Axe Training
    (Level: 2; MaxLevel: 5; Effects: [efPrmAxe]; Classes: [clWarrior]; Races: AllRaces;
    Description: 'Relentless drilling has honed your skill with axes'),

    // Polearm Dominance
    (Level: 2; MaxLevel: 5; Effects: [efPrmSpear]; Classes: [clWarrior]; Races: AllRaces;
    Description: 'Mastery of reach and leverage improves your skill with polearms'),

    // Mace Crushing
    (Level: 2; MaxLevel: 5; Effects: [efPrmMace]; Classes: [clWarrior]; Races: AllRaces;
    Description: 'Brute technique improves your skill with maces'),

    // Staff Harmony
    (Level: 2; MaxLevel: 5; Effects: [efPrmStaff]; Classes: [clMage]; Races: AllRaces;
    Description: 'A deep connection with your staff improves your skill with it'),

    // Affinity with Wands
    (Level: 2; MaxLevel: 5; Effects: [efPrmWand]; Classes: [clMage]; Races: AllRaces;
    Description: 'A natural affinity for arcane foci improves your skill with wands'),

    // Dagger Precision
    (Level: 2; MaxLevel: 5; Effects: [efPrmDagger]; Classes: [clThief, clRanger];
    Races: AllRaces;
    Description: 'Precise, practiced strikes improve your skill with daggers'),

    // Bow Archery
    (Level: 2; MaxLevel: 5; Effects: [efPrmBow]; Classes: [clRanger, clThief];
    Races: AllRaces;
    Description: 'Steady hands and a keen eye improve your skill with bows'),

    // Long Range
    (Level: 3; MaxLevel: 5; Effects: []; Classes: [clRanger];
    Races: AllRaces;
    Description: 'Your arrows fly farther, striking foes within sight'),

    // Elven Marksman
    (Level: 4; MaxLevel: 1; Effects: []; Classes: [clRanger]; Races: [rcElf];
    Description: 'Elven skill lets your arrows reach more distant foes within sight'),

    // Bodybuilding
    (Level: 3; MaxLevel: 5; Effects: [efPrmBodybuilding]; Classes: [clWarrior];
    Races: [rcHuman, rcDwarf];
    Description: 'Relentless training has forged your body into a powerful weapon'),

    // Meditation
    (Level: 2; MaxLevel: 5; Effects: [efPrmMeditation]; Classes: [clMage];
    Races: AllRaces;
    Description: 'A disciplined mind grants greater control over magical energies'),

    // Enchant Item
    (Level: 4; MaxLevel: 5; Effects: [efPrmEnchant_Item]; Classes: [clMage];
    Races: [rcHuman, rcElf, rcGnome];
    Description: 'Allows you to create more powerful magical items'),

    // Careful
    (Level: 2; MaxLevel: 3; Effects: [efPrmDV]; Classes: AllClasses; Races: AllRaces;
    Description: 'Your cautious nature helps you avoid enemy attacks. Increases DV'),

    // Elven Grace
    (Level: 5; MaxLevel: 2; Effects: [efPrmDV]; Classes: AllClasses; Races: [rcElf];
    Description: 'The natural grace of the elves makes you difficult to hit'),

    // Iron Skin
    (Level: 3; MaxLevel: 3; Effects: [efPrmPV]; Classes: [clWarrior]; Races: [rcDwarf];
    Description: 'Your skin has become as hard as iron. Increases PV'),

    // Hardy
    (Level: 5; MaxLevel: 5; Effects: [efPrmLife]; Classes: AllClasses; Races: AllRaces;
    Description: 'Your exceptional endurance increases your maximum life'),

    // Charged
    (Level: 4; MaxLevel: 5; Effects: [efPrmMana]; Classes: AllClasses; Races: AllRaces;
    Description: 'Arcane energy flows through your body. Increases maximum mana'),

    // Shadowcraft
    (Level: 3; MaxLevel: 5; Effects: [efPrmStealth]; Classes: [clThief]; Races: AllRaces;
    Description: 'Years of moving unseen have honed your stealth'),

    // Agility
    (Level: 6; MaxLevel: 2; Effects: [efPrmDodge]; Classes: AllClasses;
    Races: [rcHuman, rcElf, rcGnome];
    Description: 'Allows you to react swiftly and avoid enemy attacks'),

    // Acrobatics
    (Level: 5; MaxLevel: 3; Effects: [efPrmDodge]; Classes: [clRanger]; Races: AllRaces;
    Description: 'Years of training have made your movements swift and unpredictable'),

    // Alertness
    (Level: 3; MaxLevel: 5; Effects: [efPrmAwareness]; Classes: [clThief, clRanger];
    Races: AllRaces;
    Description: 'Heightens your senses, making you more aware of your surroundings'),

    // Evasion
    (Level: 3; MaxLevel: 4; Effects: [efPrmDodge]; Classes: [clThief]; Races: [rcElf];
    Description: 'Your agility allows you to evade attacks with greater ease'),

    // Treasure Hunter
    (Level: 4; MaxLevel: 5; Effects: [efPrmTreasureHunter]; Classes: AllClasses;
    Races: [rcGnome, rcDwarf];
    Description: 'Increases the amount of gold dropped by monsters'),

    // Gold Finder
    (Level: 3; MaxLevel: 5; Effects: [efPrmGoldFinder]; Classes: AllClasses;
    Races: AllRaces;
    Description: 'Increases the chance of finding gold on defeated monsters'),

    // Survival
    (Level: 4; MaxLevel: 5; Effects: [efPrmSurvival];
    Classes: AllClasses; Races: AllRaces;
    Description: 'Your survival instincts help you make every ration last longer'),

    // Poison Mastery
    (Level: 2; MaxLevel: 5; Effects: [efPrmPoisoning];
    Classes: [clThief]; Races: AllRaces;
    Description: 'Poisons applied to your daggers last longer and become more effective'),

    // Arcane Studies
    (Level: 5; MaxLevel: 3; Effects: []; Classes: [clMage]; Races: AllRaces;
    Description: 'Deeper study of the arcane arts lets you master more powerful spells'),

    // Critical Streak
    (Level: 5; MaxLevel: 1; Effects: []; Classes: [clThief]; Races: [rcElf];
    Description: 'Each dagger hit sharpens your deadly focus. A miss breaks the streak'),

    (Level: 5; MaxLevel: 2; Effects: []; Classes: [clThief]; Races: AllRaces;
    Description: 'A poisoned strike from the shadows leaves your foe struggling to keep pace')
    );

type
  TTalent = record
    Enum: TTalentEnum;
    Level: UInt;
  end;

type
  TTalents = class(TObject)
  private
    FPoints: Int;
    FTalent: array [0 .. TalentMax - 1] of TTalent;
    FTalentName: array [TTalentEnum] of string;
    function IndexOf(const ATalent: TTalentEnum): Integer;
    function GetTalent(I: UInt): TTalent;
    procedure SetTalent(I: UInt; const Value: TTalent);
  public
    constructor Create;
    destructor Destroy; override;
    constructor Clear;
    property Points: Int read FPoints;
    procedure GrantPoint;
    property Talent[I: UInt]: TTalent read GetTalent write SetTalent;
    function GetName(I: TTalentEnum): string;
    function GetDescription(I: TTalentEnum): string;
    function GetLevelName(I: TTalentEnum; ALevel: UInt): string;
    function Add(const ATalent: TTalentEnum): Boolean;
    function IsTalent(const ATalent: TTalentEnum): boolean;
    function IsAvailable(const ATalent: TTalentEnum): boolean;
    function GetLevel(const ATalent: TTalentEnum): UInt;
    function NextLevel(const ATalent: TTalentEnum): UInt;
    function RequiredPlayerLevel(const ATalent: TTalentEnum;
      const ALevel: UInt): UInt;
    function Count: UInt;
    function Amount: UInt;
    procedure DoTalent(Key: UInt);
  end;

implementation

uses
  SysUtils,
  TypInfo,
  Trollhunter.Scenes,
  Trollhunter.Player,
  Trollhunter.Attribute,
  Trollhunter.Skill,
  Trollhunter.Helpers;

  { TTalents }

function TTalents.Add(const ATalent: TTalentEnum): Boolean;
var
  LIndex: Integer;
begin
  Result := False;
  if (ATalent = tlNone) or not IsAvailable(ATalent) then
    Exit;
  LIndex := Self.IndexOf(ATalent);
  if (LIndex >= 0) then
  begin
    FTalent[LIndex].Level := Self.NextLevel(ATalent);
    Result := True;
    Exit;
  end;
  LIndex := Self.IndexOf(tlNone);
  if (LIndex >= 0) then
  begin
    FTalent[LIndex].Level := Self.NextLevel(ATalent);
    FTalent[LIndex].Enum := ATalent;
    Result := True;
  end;
end;

function TTalents.Count: UInt;
begin
  Result := Length(FTalent);
end;

constructor TTalents.Create;
var
  I: TTalentEnum;
  P: Pointer;
begin
  Self.Clear;
  P := TypeInfo(TTalentEnum);
  for I := Low(TTalentEnum) to High(TTalentEnum) do
    FTalentName[I] := GetEnumName(P, Ord(I)).GetName('tl');
end;

function TTalents.Amount: UInt;
begin
  Result := Ord(High(TTalentEnum)) + 1;
end;

constructor TTalents.Clear;
var
  I: UInt;
begin
  FPoints := 1;
  for I := 0 to TalentMax - 1 do
  begin
    FTalent[I].Enum := tlNone;
    FTalent[I].Level := 0;
  end;
end;

destructor TTalents.Destroy;
begin
  inherited;
end;

procedure TTalents.GrantPoint;
begin
  Inc(FPoints);
end;

procedure TTalents.DoTalent(Key: UInt);
var
  K, L: UInt;
  T: TTalentEnum;
begin
  if FPoints <= 0 then
    Exit;
  K := 0;
  for T := Low(TTalentEnum) to High(TTalentEnum) do
    if (T <> tlNone) and Self.IsAvailable(T) then
    begin
      if (Key = K) then
      begin
        L := Self.NextLevel(T);
        if not Self.Add(T) then
          Exit;
        Player.DoEffects(TalentBase[T].Effects, 0, L);
        Dec(FPoints);
        Break;
      end;
      Inc(K);
    end;
end;

function TTalents.IndexOf(const ATalent: TTalentEnum): Integer;
var
  LIndex: UInt;
begin
  Result := -1;
  for LIndex := 0 to TalentMax - 1 do
    if (FTalent[LIndex].Enum = ATalent) then
    begin
      Result := LIndex;
      Exit;
    end;
end;

function TTalents.GetLevel(const ATalent: TTalentEnum): UInt;
var
  I: UInt;
begin
  Result := 0;
  for I := 0 to TalentMax - 1 do
    if (FTalent[I].Enum = ATalent) and (FTalent[I].Level > Result) then
      Result := FTalent[I].Level;
end;

function TTalents.NextLevel(const ATalent: TTalentEnum): UInt;
begin
  Result := Self.GetLevel(ATalent) + 1;
end;

function TTalents.RequiredPlayerLevel(const ATalent: TTalentEnum;
  const ALevel: UInt): UInt;
begin
  if ATalent = tlArcane_Studies then
    Result := TalentBase[ATalent].Level + (ALevel - 1) * 2
  else
    Result := TalentBase[ATalent].Level + (ALevel - 1) * TalentLevelStep;
end;

function TTalents.IsAvailable(const ATalent: TTalentEnum): boolean;
const
  CSkillEffects: array [skStealth .. skBow] of TEffect = (
    efPrmStealth, efPrmAthletics, efPrmDodge, efPrmConcentration,
    efPrmToughness, efPrmAwareness, efPrmBodybuilding, efPrmMeditation,
    efPrmEnchant_Item, efPrmPoisoning, efPrmBlade, efPrmAxe, efPrmSpear,
    efPrmMace, efPrmDagger, efPrmStaff, efPrmWand, efPrmBow);
var
  LNextLevel: UInt;
  LSkill: TSkillEnum;
begin
  LNextLevel := Self.NextLevel(ATalent);
  Result := (Player.HClass in TalentBase[ATalent].Classes) and
    (Player.HRace in TalentBase[ATalent].Races) and
    (LNextLevel <= TalentBase[ATalent].MaxLevel) and
    (Player.Attributes.Attrib[atLev].Value >= Self.RequiredPlayerLevel(ATalent, LNextLevel));
  if not Result then
    Exit;
  for LSkill := skStealth to skBow do
    if (CSkillEffects[LSkill] in TalentBase[ATalent].Effects) and
      (Player.Skills.Skill[LSkill].Value >= SkillMax) then
    begin
      Result := False;
      Exit;
    end;
end;

function TTalents.GetDescription(I: TTalentEnum): string;
begin
  Result := TalentBase[I].Description;
end;

function TTalents.GetName(I: TTalentEnum): string;
begin
  Result := FTalentName[I];
end;

function IntToRoman(Value: UInt): string;
const
  CArabicValues: array [0 .. 12] of UInt = (1000, 900, 500, 400, 100, 90, 50, 40,
    10, 9, 5, 4, 1);
  CRomanNumerals: array [0 .. 12] of string = ('M', 'CM', 'D', 'CD', 'C', 'XC', 'L',
    'XL', 'X', 'IX', 'V', 'IV', 'I');
var
  I: UInt;
begin
  Result := '';
  if (Value = 0) then
    Exit;
  for I := 0 to 12 do
    while (Value >= CArabicValues[I]) do
    begin
      Result := Result + CRomanNumerals[I];
      Dec(Value, CArabicValues[I]);
    end;
end;

function TTalents.GetLevelName(I: TTalentEnum; ALevel: UInt): string;
begin
  if (TalentBase[I].MaxLevel <= 1) then
    Result := Self.GetName(I)
  else
    Result := Self.GetName(I) + ' ' + IntToRoman(ALevel);
end;

function TTalents.GetTalent(I: UInt): TTalent;
begin
  Result := FTalent[I];
end;

function TTalents.IsTalent(const ATalent: TTalentEnum): boolean;
begin
  Result := Self.IndexOf(ATalent) >= 0;
end;

procedure TTalents.SetTalent(I: UInt; const Value: TTalent);
begin
  FTalent[I] := Value;
end;

end.
