unit Trollhunter.Spell;

interface

uses
  Trollhunter.UI,
  Trollhunter.Types,
  Trollhunter.Effect,
  Trollhunter.Spell.School,
  Trollhunter.Projectile.Types;

type
  TSpellEnum = (
    spNone,

    spManaShield,    {Arcane I}
    spHeal,          {Divine I}
    spRegeneration,  {Nature I}
    spCurse,         {Shadow I}
    spFireArrow,     {Elemental I}

    spTeleport,      {Arcane II}
    spCurePoison,    {Divine II}
    spVerdantSpear,  {Nature II}
    spDrainLife,     {Shadow II}
    spIgnite,        {Elemental II}

    spTownPortal,    {Arcane III}
    spCureWeakness,  {Divine III}
    spNatureEye,     {Nature III}
    spBlind,         {Shadow III}
    spLightning,     {Elemental III}

    spIdentify,      {Arcane IV}
                     {Divine IV}
                     {Nature IV}
                     {Shadow IV}
                     {Elemental IV}

    spInfusion       {Arcane V}
                     {Divine V}
                     {Nature V}
                     {Shadow V}
                     {Elemental V}
    );

const
  TargetedStatusSpells: set of TSpellEnum = [spCurse, spBlind];

type
  TSpellAttackResult = (sarRejected, sarMissed, sarHit);

  TSpellData = record
    Name: string;
    School: TSpellSchoolEnum;
    Level: UInt;
    Tier: UInt;
    ManaCost: UInt;
    Effects: TEffects;
    Description: string;
    Icon: TIconEnum;
    Value: Int;
    MinDamage: UInt;
    MaxDamage: UInt;
    Projectile: TProjectileEnum;
  end;

function GetSpellData(const ASpellEnum: TSpellEnum): TSpellData;

implementation

const
  CSpellData: array[TSpellEnum] of TSpellData = (

    // None
    (Name: '';
    School: scArcane;
    Level: 0;
    Tier: 0;
    ManaCost: 0;
    Effects: [];
    Description: '';
    Icon: icCharg;
    Value: 0;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),

    // Arcane I: Mana Shield
    (Name: 'Mana Shield';
    School: scArcane;
    Level: 1;
    Tier: 1;
    ManaCost: 75;
    Effects: [efManaShield];
    Description: 'Absorbs damage using mana';
    Icon: icShield;
    Value: 5;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Divine I: Heal
    (Name: 'Heal';
    School: scDivine;
    Level: 1;
    Tier: 1;
    ManaCost: 20;
    Effects: [efLife];
    Description: 'Restores health';
    Icon: icLife;
    Value: 25;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Nature I: Regeneration
    (Name: 'Regeneration';
    School: scNature;
    Level: 2;
    Tier: 1;
    ManaCost: 22;
    Effects: [efRegeneration];
    Description: 'Restores 1 health per turn';
    Icon: icLife;
    Value: 20;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Shadow I: Curse
    (Name: 'Curse';
    School: scShadow;
    Level: 2;
    Tier: 1;
    ManaCost: 30;
    Effects: [efWeaken];
    Description: 'Weakens the target';
    Icon: icMana;
    Value: 15;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Elemental I: Fire Arrow
    (Name: 'Fire Arrow';
    School: scElemental;
    Level: 1;
    Tier: 1;
    ManaCost: 1;
    Effects: [];
    Description: 'Hurls a flaming arrow at the target';
    Icon: icCharg;
    Value: 0;
    MinDamage: 2;
    MaxDamage: 4;
    Projectile: prFireArrow;
    ),

    // Arcane II: Teleport
    (Name: 'Teleport';
    School: scArcane;
    Level: 4;
    Tier: 2;
    ManaCost: 45;
    Effects: [efTeleportation];
    Description: 'Teleports you to a random nearby location';
    Icon: icFlag;
    Value: 0;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Divine II: Cure Poison
    (Name: 'Cure Poison';
    School: scDivine;
    Level: 3;
    Tier: 2;
    ManaCost: 35;
    Effects: [efCurePoison];
    Description: 'Shortens poisoning by 15 turns';
    Icon: icDrop;
    Value: 15;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Nature II: Verdant Spear
    (Name: 'Verdant Spear';
    School: scNature;
    Level: 4;
    Tier: 2;
    ManaCost: 2;
    Effects: [];
    Description: 'Conjures a spear of pure nature energy';
    Icon: icCharg;
    Value: 0;
    MinDamage: 3;
    MaxDamage: 9;
    Projectile: prVerdantSpear;
    ),
    // Shadow II: Drain Life
    (Name: 'Drain Life';
    School: scShadow;
    Level: 4;
    Tier: 2;
    ManaCost: 35;
    Effects: [efDrain];
    Description: 'Drains the life force of the target';
    Icon: icLife;
    Value: 15;
    MinDamage: 4;
    MaxDamage: 8;
    Projectile: prDarkArrow;
    ),
    // Elemental II: Ignite
    (Name: 'Ignite';
    School: scElemental;
    Level: 3;
    Tier: 2;
    ManaCost: 12;
    Effects: [efBurn];
    Description: 'Sets the target ablaze';
    Icon: icFire;
    Value: 5;
    MinDamage: 3;
    MaxDamage: 7;
    Projectile: prFireArrow;
    ),

    // Arcane III: Town Portal
    (Name: 'Town Portal';
    School: scArcane;
    Level: 6;
    Tier: 3;
    ManaCost: 75;
    Effects: [efTownPortal];
    Description: 'Opens a portal back to town';
    Icon: icStar;
    Value: 0;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Divine III: Cure Weakness
    (Name: 'Cure Weakness';
    School: scDivine;
    Level: 5;
    Tier: 3;
    ManaCost: 45;
    Effects: [efCureWeak];
    Description: 'Cures weakness';
    Icon: icLife;
    Value: 0;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Nature III: Nature's Eye
    (Name: 'Nature''s Eye';
    School: scNature;
    Level: 6;
    Tier: 3;
    ManaCost: 35;
    Effects: [efVision];
    Description: 'Temporarily extends normal sight; walls block vision';
    Icon: icVision;
    Value: 3;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Shadow III: Blind
    (Name: 'Blind';
    School: scShadow;
    Level: 6;
    Tier: 3;
    ManaCost: 55;
    Effects: [efBlind];
    Description: 'Blinds the target';
    Icon: icVision;
    Value: 10;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),
    // Elemental III: Lightning
    (Name: 'Lightning';
    School: scElemental;
    Level: 6;
    Tier: 3;
    ManaCost: 3;
    Effects: [];
    Description: 'Strikes the target with a lightning';
    Icon: icLightning;
    Value: 0;
    MinDamage: 1;
    MaxDamage: 12;
    Projectile: prLightning;
    ),

    // Arcane IV: Identify
    (Name: 'Identify';
    School: scArcane;
    Level: 8;
    Tier: 4;
    ManaCost: 80;
    Effects: [efIdentification];
    Description: 'Identifies an unknown item';
    Icon: icQuestion;
    Value: 0;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    ),

    // Arcane V: Infusion
    (Name: 'Infusion';
    School: scArcane;
    Level: 10;
    Tier: 5;
    ManaCost: 100;
    Effects: [efCraftAtr];
    Description: 'Adds 1-3 Str/Dex/Wil/Per to suffix-free gear';
    Icon: icCharg;
    Value: 0;
    MinDamage: 0;
    MaxDamage: 0;
    Projectile: prNone;
    )
    );

function GetSpellData(const ASpellEnum: TSpellEnum): TSpellData;
begin
  Result := CSpellData[ASpellEnum];
end;

end.
