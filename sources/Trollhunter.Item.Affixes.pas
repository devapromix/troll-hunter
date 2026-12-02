unit Trollhunter.Item.Affixes;

interface

uses
  Trollhunter.Types,
  Trollhunter.Effect,
  Trollhunter.Creature,
  Trollhunter.Item.Types,
  Trollhunter.Item.Common;

{ #todo : Add pref Deft for daggers and bows }

type
  TSuffixBase = record
    Level: TMinMax;
    Price: UInt;
    Occurence: TSetOfItem;
    MaxDurability: TMinMax;
    Defense: TMinMax;
    Damage: TBaseDamage;
    Life: TMinMax;
    Mana: TMinMax;
    Strength: TMinMax;
    Dexterity: TMinMax;
    Willpower: TMinMax;
    Perception: TMinMax;
    Value: TMinMax;
    PrmValue: UInt;
    Rare: boolean;
    Effects: TEffects;
  end;

type
  TSuffixEnum = (
    // None
    None,
    // Vision I
    of_Radiance, of_the_Sun,
    // Potions, Antidote, Elixirs, Extracts
    of_Minor_Healing, of_Healing, of_Minor_Mana, of_Mana, of_Rejuvenation,
    of_Fortifying, of_Antidote, of_Soothing, of_Poultice, of_Berserk,
    // Rare Life Elixirs
    of_Vigor, of_Vitality, of_the_Greatwolf, of_the_Giant, of_the_Colossus,
    of_the_Behemoth, of_Immortality,
    // Rare Mana Elixirs
    of_Insight, of_Clarity, of_the_Adept, of_the_Magus, of_the_Sage,
    of_the_Archmage, of_the_Unicorn,
    // Oil I - V
    of_Blacksmith, of_Mastery, of_Sharpness, of_Fortitude, of_Artisanship,
    // Life I - VII
    of_Hale, of_Lifeblood, of_the_Heart, of_Stalwart, of_Resilience, of_the_Oak,
    of_the_Eternal,
    // Mana I - VII
    of_the_Novice, of_the_Acolyte, of_the_Scholar, of_the_Mystic,
    of_the_Arcanist, of_the_Enchanter, of_the_Archon,
    // Life and Mana I - VII
    of_Harmony, of_Symbiosis, of_the_Twins, of_the_Duality, of_the_Equilibrium,
    of_the_Confluence, of_the_Unity,
    // Defense I - VII
    of_the_Shield, of_the_Bulwark, of_the_Bastion, of_the_Rampart,
    of_the_Citadel, of_the_Aegis, of_the_Invincible,
    // Damage I - VII
    of_the_Fang, of_the_Claw, of_the_Blade, of_the_Razor, of_the_Slaughter,
    of_the_Annihilation, of_the_Oblivion,
    // Durability I - VII
    of_Craftsmanship, of_Durability, of_Sturdiness, of_Structure, of_Endurance,
    of_the_Ages, of_Permanence,
    // Strength I - VII
    of_the_Brute, of_the_Lion, of_the_Bear, of_the_Leviathan, of_the_Goliath,
    of_the_Titan, of_the_Gods,
    // Dexterity I - VII
    of_the_Mongoose, of_the_Fox, of_the_Lynx, of_the_Falcon, of_the_Panther,
    of_the_Leopard, of_the_Jaguar,
    // Willpower I - VII
    of_Focus, of_Energy, of_Brilliance, of_Resolve, of_the_Medusa, of_Wizardry,
    of_the_Mind,
    // Perception I - VII
    of_Awareness, of_Perception, of_the_Seer, of_Divination, of_True_Sight,
    of_Foresight, of_Omniscience,
    // Additional All Attributes I - VII
    of_the_Sky, of_the_Meteor, of_the_Comet, of_the_Heavens, of_the_Galaxy,
    of_the_Universe, of_the_Infinite,
    // Staves and Wands I - VII
    of_the_Eternal_Wanderer, of_Sorcery, of_Meditation, of_Power, of_Balance,
    of_Dominance, of_Death,
    // Replenish Life I - III
    of_the_Lizard, of_the_Starfish, of_the_Phoenix,
    // Regeneration Mana I - III
    of_Regeneration, of_the_Newt, of_the_Flatworm,
    // Life After Each Kill I - III
    of_Success, of_Victory, of_Triumph,
    // Mana After Each Kill I - III
    of_Absorption, of_Osmosis, of_Consumption,
    // Extra Gold from Monsters I - III
    of_the_Thief, of_Plunder, of_Greed,
    // Quiver Capacity I - III
    of_the_Fletcher, of_Plenty, of_the_Marksman,
    // Wand Capacity I - III
    of_the_Channeler, of_the_Conduit, of_the_Reservoir);

const
  DefenseSuffixes = [of_the_Shield .. of_the_Invincible];
  DamageSuffixes = [of_the_Fang .. of_the_Oblivion];
  DurabilitySuffixes = [of_Craftsmanship .. of_Permanence];
  QuiverCapacitySuffixes = [of_the_Fletcher .. of_the_Marksman];
  WandCapacitySuffixes = [of_the_Channeler .. of_the_Reservoir];

const
  SuffixBase: array [TSuffixEnum] of TSuffixBase = (
    // None
    (
    Level: (Min: 0; Max: 0);
    Price: 0;
    Occurence: [];
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Radiance (Vision I)
    (Level: (Min: 1; Max: 15); Price: 1000; Occurence: JewelryTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Sun (Vision II)
    (Level: (Min: 1; Max: 15); Price: 1000; Occurence: JewelryTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: True;
    Effects: [];
    ),

    // of Minor Healing (Flask I)
    (Level: (Min: 1; Max: 1); Price: 0; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [efLife]; ),
    // of Healing (Flask I - XII)
    (Level: (Min: 1; Max: 15); Price: 0; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efLife]; ),
    // of Minor Mana (Flask I)
    (Level: (Min: 1; Max: 1); Price: 0; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [efMana]; ),
    // of Mana (Flask I - XII)
    (Level: (Min: 1; Max: 15); Price: 0; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efMana]; ),
    // of Rejuvenation (Flask I - XII)
    (Level: (Min: 1; Max: 15); Price: 45; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efLife, efMana]; ),
    // of Fortifying (Flask I)
    (Level: (Min: 1; Max: 1); Price: 75; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0); PrmValue: 0;
    Rare: False;
    Effects: [efCureWeak]; ),
    // of Antidote (Flask I - XII)
    (Level: (Min: 1; Max: 15); Price: 65; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efCurePoison]; ),
    // of Soothing (Flask I - XII)
    (Level: (Min: 1; Max: 15); Price: 20; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efLife, efMana, efFood]; ),
    // of Poultice (Flask I - XII)
    (Level: (Min: 1; Max: 15); Price: 45; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efLife, efMana, efCurePoison]; ),
    // of Berserk (Flask I - XII)
    (Level: (Min: 1; Max: 15); Price: 25; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efBerserk]; ),

    // (Perma Life I)
    (Level: (Min: 1; Max: 3); Price: 2000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 1; Rare: True; Effects: [efPrmLife]; ),
    // (Perma Life II)
    (Level: (Min: 2; Max: 5); Price: 3000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 2; Rare: True; Effects: [efPrmLife]; ),
    // (Perma Life III)
    (Level: (Min: 3; Max: 7); Price: 4000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 3; Rare: True; Effects: [efPrmLife]; ),
    // (Perma Life IV)
    (Level: (Min: 4; Max: 9); Price: 5000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 4; Rare: True; Effects: [efPrmLife]; ),
    // of the Greatwolf (Perma Life V)
    (Level: (Min: 5; Max: 11); Price: 6000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 5; Rare: True; Effects: [efPrmLife]; ),
    // of the Ogre (Perma Life VI)
    (Level: (Min: 6; Max: 13); Price: 7000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 6; Rare: True; Effects: [efPrmLife]; ),
    // of the Troll (Perma Life VII)
    (Level: (Min: 7; Max: 15); Price: 8000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 7; Rare: True; Effects: [efPrmLife]; ),

    // (Perma Mana I)
    (Level: (Min: 1; Max: 3); Price: 2000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 1; Rare: True; Effects: [efPrmMana]; ),
    // (Perma Mana II)
    (Level: (Min: 1; Max: 5); Price: 3000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 2; Rare: True; Effects: [efPrmMana]; ),
    // (Perma Mana III)
    (Level: (Min: 1; Max: 7); Price: 4000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 3; Rare: True; Effects: [efPrmMana]; ),
    // (Perma Mana IV)
    (Level: (Min: 1; Max: 9); Price: 5000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 4; Rare: True; Effects: [efPrmMana]; ),
    // (Perma Mana V)
    (Level: (Min: 1; Max: 11); Price: 6000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 5; Rare: True; Effects: [efPrmMana]; ),
    // (Perma Mana VI)
    (Level: (Min: 1; Max: 13); Price: 7000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 6; Rare: True; Effects: [efPrmMana]; ),
    // of the Unicorn (Perma Mana VII)
    (Level: (Min: 1; Max: 15); Price: 8000; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 7; Rare: True; Effects: [efPrmMana]; ),

    // of Blacksmith (Oil I)
    (Level: (Min: 1; Max: 3); Price: 100; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 5; Max: 9); PrmValue: 0;
    Rare: False;
    Effects: [efRepair]; ),
    // of Mastery (Oil II)
    (Level: (Min: 2; Max: 6); Price: 200; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 10; Max: 14); PrmValue: 0;
    Rare: False;
    Effects: [efRepair]; ),
    // of Sharpness (Oil III)
    (Level: (Min: 3; Max: 9); Price: 300; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 15; Max: 19); PrmValue: 0;
    Rare: False;
    Effects: [efRepair]; ),
    // of Fortitude (Oil VI)
    (Level: (Min: 4; Max: 12); Price: 400; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 20; Max: 24); PrmValue: 0;
    Rare: False;
    Effects: [efRepair]; ),
    // of Permanence (Oil V)
    (Level: (Min: 5; Max: 15); Price: 500; Occurence: FlaskTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 25; Max: 30); PrmValue: 0;
    Rare: True; Effects: [efRepair]; ),

    // (Life I)
    (Level: (Min: 1; Max: 3); Price: 100; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 1; Max: 4); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life II)
    (Level: (Min: 2; Max: 5); Price: 200; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 5; Max: 8); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life III)
    (Level: (Min: 3; Max: 7); Price: 300; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 9; Max: 12); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life IV)
    (Level: (Min: 4; Max: 9); Price: 400; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 13; Max: 16); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life V)
    (Level: (Min: 5; Max: 11); Price: 500; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 17; Max: 20); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life VI)
    (Level: (Min: 6; Max: 13); Price: 750; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 21; Max: 25); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life VII)
    (Level: (Min: 7; Max: 15); Price: 1000; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 26; Max: 30); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // (Mana I)
    (Level: (Min: 1; Max: 3); Price: 100; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 0; Max: 0); Mana: (Min: 1; Max: 4); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Mana II)
    (Level: (Min: 2; Max: 5); Price: 200; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 0; Max: 0); Mana: (Min: 5; Max: 8); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Mana III)
    (Level: (Min: 3; Max: 7); Price: 300; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 0; Max: 0); Mana: (Min: 9; Max: 12); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Mana IV)
    (Level: (Min: 4; Max: 9); Price: 400; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 0; Max: 0); Mana: (Min: 13; Max: 16); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Mana V)
    (Level: (Min: 5; Max: 11); Price: 500; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 0; Max: 0); Mana: (Min: 17; Max: 20); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Mana VI)
    (Level: (Min: 6; Max: 13); Price: 750; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 0; Max: 0); Mana: (Min: 21; Max: 25); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Mana VII)
    (Level: (Min: 7; Max: 15); Price: 1000; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 0; Max: 0); Mana: (Min: 26; Max: 30); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // (Life and Mana I)
    (Level: (Min: 1; Max: 3); Price: 150; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 1; Max: 3); Mana: (Min: 1; Max: 3); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life and Mana II)
    (Level: (Min: 2; Max: 5); Price: 300; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 4; Max: 6); Mana: (Min: 4; Max: 6); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life and Mana III)
    (Level: (Min: 3; Max: 7); Price: 500; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 7; Max: 9); Mana: (Min: 7; Max: 9); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life and Mana IV)
    (Level: (Min: 4; Max: 9); Price: 700; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 10; Max: 12); Mana: (Min: 10; Max: 12); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life and Mana V)
    (Level: (Min: 5; Max: 11); Price: 1000; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 13; Max: 17); Mana: (Min: 13; Max: 17); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life and Mana VI)
    (Level: (Min: 6; Max: 13); Price: 1500; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 18; Max: 23); Mana: (Min: 18; Max: 23); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Life and Mana VII)
    (Level: (Min: 7; Max: 15); Price: 2000; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Life: (Min: 24; Max: 30); Mana: (Min: 23; Max: 30); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // (Defense I)
    (Level: (Min: 1; Max: 3); Price: 100; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 1; Max: 4); 
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Defense II)
    (Level: (Min: 2; Max: 5); Price: 200; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 5; Max: 8); 
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Defense III)
    (Level: (Min: 3; Max: 7); Price: 300; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 9; Max: 12); 
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Defense IV)
    (Level: (Min: 4; Max: 9); Price: 400; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 11; Max: 16); 
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Defense V)
    (Level: (Min: 5; Max: 11); Price: 500; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 17; Max: 20); 
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Defense VI)
    (Level: (Min: 6; Max: 13); Price: 750; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 20; Max: 25); 
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Defense VII)
    (Level: (Min: 7; Max: 15); Price: 1000; Occurence: DefenseTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 25; Max: 30); 
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // (Damage I)
    (Level: (Min: 1; Max: 3); Price: 250; Occurence: DamageTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 1; Max: 3); MaxDamage: (Min: 3; Max: 5)); 
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Damage II)
    (Level: (Min: 2; Max: 5); Price: 500; Occurence: DamageTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 3; Max: 6); MaxDamage: (Min: 6; Max: 10)); 
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Damage III)
    (Level: (Min: 3; Max: 7); Price: 800; Occurence: DamageTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 6; Max: 9); MaxDamage: (Min: 9; Max: 15)); 
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Damage IV)
    (Level: (Min: 4; Max: 9); Price: 1000; Occurence: DamageTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 9; Max: 12); MaxDamage: (Min: 12; Max: 20)); 
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Damage V)
    (Level: (Min: 5; Max: 11); Price: 1500; Occurence: DamageTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 12; Max: 15); MaxDamage: (Min: 15; Max: 25)); 
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Damage VI)
    (Level: (Min: 6; Max: 13); Price: 2000; Occurence: DamageTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 15; Max: 18); MaxDamage: (Min: 18; Max: 30)); 
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Damage VII)
    (Level: (Min: 7; Max: 15); Price: 2500; Occurence: DamageTypeItems;
    MaxDurability: (Min: 0; Max: 0); Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 18; Max: 20); MaxDamage: (Min: 21; Max: 35)); 
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of Craftmanship (Durability I)
    (Level: (Min: 1; Max: 3); Price: 100;
    Occurence: (SmithTypeItems - JewelryTypeItems) + QuiverTypeItems;
    MaxDurability: (Min: 10;
    Max: 20); 
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Durability (Durability II)
    (Level: (Min: 2; Max: 5); Price: 200;
    Occurence: (SmithTypeItems - JewelryTypeItems) + QuiverTypeItems;
    MaxDurability: (Min: 20;
    Max: 30); 
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Sturdiness (Durability III)
    (Level: (Min: 3; Max: 7); Price: 300;
    Occurence: (SmithTypeItems - JewelryTypeItems) + QuiverTypeItems;
    MaxDurability: (Min: 30;
    Max: 40); 
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Structure (Durability IV)
    (Level: (Min: 4; Max: 9); Price: 400;
    Occurence: (SmithTypeItems - JewelryTypeItems) + QuiverTypeItems;
    MaxDurability: (Min: 40;
    Max: 50); 
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Endurance (Durability V)
    (Level: (Min: 5; Max: 11); Price: 500;
    Occurence: (SmithTypeItems - JewelryTypeItems) + QuiverTypeItems;
    MaxDurability: (Min: 50;
    Max: 60); 
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Ages (Durability VI)
    (Level: (Min: 6; Max: 13); Price: 750;
    Occurence: (SmithTypeItems - JewelryTypeItems) + QuiverTypeItems;
    MaxDurability: (Min: 60;
    Max: 70); 
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Permanance (Durability VII)
    (Level: (Min: 7; Max: 15); Price: 1000;
    Occurence: (SmithTypeItems - JewelryTypeItems) + QuiverTypeItems;
    MaxDurability: (Min: 70;
    Max: 80); 
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of the Brute (Strength I)
    (Level: (Min: 1; Max: 3); Price: 200; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 1; Max: 2); 
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Lion (Strength II)
    (Level: (Min: 2; Max: 5); Price: 400; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 3; Max: 5); 
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Bear (Strength III)
    (Level: (Min: 3; Max: 7); Price: 600; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 6; Max: 9); 
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Leviathan (Strength IV)
    (Level: (Min: 4; Max: 9); Price: 800; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 10; Max: 14); 
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Goliath (Strength V)
    (Level: (Min: 5; Max: 11); Price: 1000; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 15; Max: 20); 
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Titan (Strength VI)
    (Level: (Min: 6; Max: 13); Price: 1500; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 21; Max: 25); 
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Gods (Strength VII)
    (Level: (Min: 7; Max: 15); Price: 2000; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 26; Max: 30); 
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of the Mongoose (Dexterity I)
    (Level: (Min: 1; Max: 3); Price: 200;
    Occurence: SmithTypeItems + QuiverTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 1; Max: 2); 
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Fox (Dexterity II)
    (Level: (Min: 2; Max: 5); Price: 400;
    Occurence: SmithTypeItems + QuiverTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 3; Max: 5); 
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Lynx (Dexterity III)
    (Level: (Min: 3; Max: 7); Price: 600;
    Occurence: SmithTypeItems + QuiverTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 6; Max: 9); 
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Falcon (Dexterity IV)
    (Level: (Min: 4; Max: 9); Price: 800;
    Occurence: SmithTypeItems + QuiverTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 10;
    Max: 14); 
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Panther (Dexterity V)
    (Level: (Min: 5; Max: 11); Price: 1000;
    Occurence: SmithTypeItems + QuiverTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 15;
    Max: 20); 
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Leopard (Dexterity VI)
    (Level: (Min: 6; Max: 13); Price: 1500;
    Occurence: SmithTypeItems + QuiverTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 21;
    Max: 25); 
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Jaguar (Dexterity VII)
    (Level: (Min: 7; Max: 15); Price: 2000;
    Occurence: SmithTypeItems + QuiverTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 26;
    Max: 30); 
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // (Willpower I)
    (Level: (Min: 1; Max: 3); Price: 200; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 1; Max: 2); 
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Willpower II)
    (Level: (Min: 2; Max: 5); Price: 400; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 3; Max: 5); 
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Willpower III)
    (Level: (Min: 3; Max: 7); Price: 600; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 6; Max: 9); 
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Willpower IV)
    (Level: (Min: 4; Max: 9); Price: 800; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 10; Max: 14); 
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Willpower V)
    (Level: (Min: 5; Max: 11); Price: 1000; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 15; Max: 20); 
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Willpower VI)
    (Level: (Min: 6; Max: 13); Price: 1500; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 21; Max: 25); 
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Willpower VII)
    (Level: (Min: 7; Max: 15); Price: 2000; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 26; Max: 30); 
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // (Perception I)
    (Level: (Min: 1; Max: 3); Price: 200; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 1; Max: 2); 
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Perception II)
    (Level: (Min: 2; Max: 5); Price: 400; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 3; Max: 5); 
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Perception III)
    (Level: (Min: 3; Max: 7); Price: 600; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 6; Max: 9); 
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Perception IV)
    (Level: (Min: 4; Max: 9); Price: 800; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 10; Max: 14); 
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Perception V)
    (Level: (Min: 5; Max: 11); Price: 1000; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 15; Max: 20); 
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Perception VI)
    (Level: (Min: 6; Max: 13); Price: 1500; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 21; Max: 25); 
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // (Perception VII)
    (Level: (Min: 7; Max: 15); Price: 2000; Occurence: SmithTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 26; Max: 30); 
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of the Sky (Additional All Attributes I)
    (Level: (Min: 1; Max: 3); Price: 400; Occurence: JewelryTypeItems; 
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Meteor (Additional All Attributes II)
    (Level: (Min: 2; Max: 5); Price: 800; Occurence: JewelryTypeItems; 
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Comet (Additional All Attributes III)
    (Level: (Min: 3; Max: 7); Price: 1200; Occurence: JewelryTypeItems; 
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Heavens (Additional All Attributes IV)
    (Level: (Min: 4; Max: 9); Price: 1600; Occurence: JewelryTypeItems; 
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Galaxy (Additional All Attributes V)
    (Level: (Min: 5; Max: 11); Price: 2000; Occurence: JewelryTypeItems; 
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Universe (Additional All Attributes VI)
    (Level: (Min: 6; Max: 13); Price: 2500; Occurence: JewelryTypeItems; 
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Infinite (Additional All Attributes VII)
    (Level: (Min: 7; Max: 15); Price: 3000; Occurence: JewelryTypeItems; 
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of the Eternal Wanderer (Staves and Wands I)
    (Level: (Min: 1; Max: 3); Price: 600; Occurence: MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 5; Max: 10); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Sorcery (Staves and Wands II)
    (Level: (Min: 2; Max: 5); Price: 900; Occurence: MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 15; Max: 20); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Meditation (Staves and Wands III)
    (Level: (Min: 3; Max: 7); Price: 1200; Occurence: MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 25; Max: 30); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Power (Staves and Wands IV)
    (Level: (Min: 4; Max: 9); Price: 1500; Occurence: MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 35; Max: 40); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Balance (Staves and Wands V)
    (Level: (Min: 5; Max: 11); Price: 1800; Occurence: MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 45; Max: 50); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Dominance (Staves and Wands VI)
    (Level: (Min: 6; Max: 13); Price: 2100; Occurence: MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 55; Max: 60); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Death (Staves and Wands VII)
    (Level: (Min: 7; Max: 15); Price: 2400; Occurence: MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 65; Max: 70); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of the Lizard (Replenish Life I)
    (Level: (Min: 1; Max: 3); Price: 100;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 1; Max: 3); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Starfish (Replenish Life II)
    (Level: (Min: 4; Max: 8); Price: 150;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 4; Max: 6); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Phoenix (Replenish Life III)
    (Level: (Min: 9; Max: 15); Price: 200;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 7; Max: 10); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of Regeneration (Regeneration Mana I)
    (Level: (Min: 1; Max: 3); Price: 100;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 1; Max: 4); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Newt (Regeneration Mana II)
    (Level: (Min: 4; Max: 8); Price: 150;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 5; Max: 9); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Flatworm (Regeneration Mana III)
    (Level: (Min: 9; Max: 15); Price: 200;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 10; Max: 15); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of Success (Life After Each Kill I),
    (Level: (Min: 1; Max: 3); Price: 100;
    Occurence: JewelryTypeItems + SmithTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 1; Max: 2); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Victory (Life After Each Kill II),
    (Level: (Min: 4; Max: 8); Price: 150;
    Occurence: JewelryTypeItems + SmithTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 3; Max: 4); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Triumph (Life After Each Kill III),
    (Level: (Min: 9; Max: 15); Price: 200;
    Occurence: JewelryTypeItems + SmithTypeItems; MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 5; Max: 6); 
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of Absorption (Mana After Each Kill I),
    (Level: (Min: 1; Max: 3); Price: 100;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 1; Max: 3); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Osmosis (Mana After Each Kill II),
    (Level: (Min: 4; Max: 8); Price: 150;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 4; Max: 6); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Consumption (Mana After Each Kill III),
    (Level: (Min: 9; Max: 15); Price: 200;
    Occurence: JewelryTypeItems + MagicWeaponTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 7; Max: 9); 
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 0; Max: 0);
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of (Extra Gold from Monsters I),
    (Level: (Min: 1; Max: 3); Price: 150; Occurence: JewelryTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 10); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of (Extra Gold from Monsters II),
    (Level: (Min: 4; Max: 8); Price: 200; Occurence: JewelryTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 11; Max: 25); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of (Extra Gold from Monsters III),
    (Level: (Min: 9; Max: 15); Price: 250; Occurence: JewelryTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 26; Max: 50); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of the Fletcher (Quiver Capacity I),
    (Level: (Min: 1; Max: 3); Price: 100; Occurence: QuiverTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 1; Max: 50); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of Plenty (Quiver Capacity II),
    (Level: (Min: 4; Max: 8); Price: 200; Occurence: QuiverTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 51; Max: 100); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Marksman (Quiver Capacity III),
    (Level: (Min: 9; Max: 15); Price: 300; Occurence: QuiverTypeItems;
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 101; Max: 150); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),

    // of the Channeler (Wand Capacity I),
    (Level: (Min: 1; Max: 3); Price: 200; Occurence: [itWand];
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 20; Max: 30); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Conduit (Wand Capacity II),
    (Level: (Min: 4; Max: 8); Price: 400; Occurence: [itWand];
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 50; Max: 60); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    ),
    // of the Reservoir (Wand Capacity III),
    (Level: (Min: 9; Max: 15); Price: 600; Occurence: [itWand];
    MaxDurability: (Min: 0; Max: 0);
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0); MaxDamage: (Min: 0; Max: 0));
    Life: (Min: 0; Max: 0);
    Mana: (Min: 0; Max: 0);
    Strength: (Min: 0; Max: 0);
    Dexterity: (Min: 0; Max: 0);
    Willpower: (Min: 0; Max: 0);
    Perception: (Min: 0; Max: 0);
    Value: (Min: 80; Max: 90); 
    PrmValue: 0;
    Rare: False;
    Effects: [];
    )

    );

type
  TPrefixEnum = (pfNone,
    // Damage
    pfCrude, pfFine, pfSuperior, pfExquisite, pfExceptional, pfMasterwork,
    pfLegendary,
    // Durability
    pfFragile, pfReinforced, pfSolid, pfSturdy, pfHardened, pfTempered,
    pfIndestructible,
    // Defense
    pfCracked, pfStrong, pfStalwart, pfFortified, pfGlorious,
    pfSaintly, pfDivine,
    // Price
    pfSilver, pfGolden, pfMithril
    );

type
  TPrefixBase = record
    Level: TMinMax;
    Price: Int;
    Occurence: TSetOfItem;
    DamagePercent: integer;
    DurabilityPercent: integer;
    DefensePercent: integer;
    PricePercent: integer;
    Rare: boolean;
  end;

const
  PrefixBase: array [TPrefixEnum] of TPrefixBase = (
    // None
    (Level: (Min: 1; Max: 1); Price: 0; Occurence: [];
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: False),

    // Crude (Damage I)
    (Level: (Min: 1; Max: 15); Price: -50; Occurence: WeaponTypeItems;
    DamagePercent: -20; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Fine (Damage II)
    (Level: (Min: 1; Max: 15); Price: 50; Occurence: WeaponTypeItems;
    DamagePercent: 20; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Superior (Damage III)
    (Level: (Min: 2; Max: 15); Price: 100; Occurence: WeaponTypeItems;
    DamagePercent: 35; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Exquisite (Damage IV)
    (Level: (Min: 3; Max: 15); Price: 200; Occurence: WeaponTypeItems;
    DamagePercent: 50; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Exceptional (Damage V)
    (Level: (Min: 4; Max: 15); Price: 400; Occurence: WeaponTypeItems;
    DamagePercent: 65; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: True),
    // Masterwork (Damage VI)
    (Level: (Min: 5; Max: 15); Price: 700; Occurence: WeaponTypeItems;
    DamagePercent: 80; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: True),
    // Legendary (Damage VII)
    (Level: (Min: 6; Max: 15); Price: 1000; Occurence: WeaponTypeItems;
    DamagePercent: 100; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 0; Rare: True),

    // Fragile (Durability I)
    (Level: (Min: 1; Max: 15); Price: -50; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: -20; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Reinforced (Durability II)
    (Level: (Min: 1; Max: 15); Price: 50; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 20; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Solid (Durability III)
    (Level: (Min: 2; Max: 15); Price: 100; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 35; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Sturdy (Durability IV)
    (Level: (Min: 3; Max: 15); Price: 200; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 50; DefensePercent: 0;
    PricePercent: 0; Rare: False),
    // Hardened (Durability V)
    (Level: (Min: 4; Max: 15); Price: 400; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 70; DefensePercent: 0;
    PricePercent: 0; Rare: True),
    // Tempered (Durability VI)
    (Level: (Min: 5; Max: 15); Price: 700; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 100; DefensePercent: 0;
    PricePercent: 0; Rare: True),
    // Indestructible (Durability VII)
    (Level: (Min: 6; Max: 15); Price: 1000; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 150; DefensePercent: 0;
    PricePercent: 0; Rare: True),

    // Cracked (Defense I)
    (Level: (Min: 1; Max: 15); Price: -50; Occurence: ArmorTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: -20;
    PricePercent: 0; Rare: False),
    // Strong (Defense II)
    (Level: (Min: 1; Max: 15); Price: 60; Occurence: ArmorTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 20;
    PricePercent: 0; Rare: False),
    // Stalwart (Defense III)
    (Level: (Min: 2; Max: 15); Price: 125; Occurence: ArmorTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 35;
    PricePercent: 0; Rare: False),
    // Fortified (Defense IV)
    (Level: (Min: 3; Max: 15); Price: 250; Occurence: ArmorTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 50;
    PricePercent: 0; Rare: False),
    // Glorious (Defense V)
    (Level: (Min: 4; Max: 15); Price: 500; Occurence: ArmorTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 65;
    PricePercent: 0; Rare: True),
    // Saintly (Defense VI)
    (Level: (Min: 5; Max: 15); Price: 900; Occurence: ArmorTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 80;
    PricePercent: 0; Rare: True),
    // Divine (Defense VII)
    (Level: (Min: 6; Max: 15); Price: 1300; Occurence: ArmorTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 100;
    PricePercent: 0; Rare: True),

    // Silver (Price I)
    (Level: (Min: 1; Max: 15); Price: 150; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 25; Rare: True),
    // Golden (Price II)
    (Level: (Min: 5; Max: 15); Price: 400; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 45; Rare: True),
    // Mithril (Price III)
    (Level: (Min: 9; Max: 15); Price: 800; Occurence: SmithTypeItems;
    DamagePercent: 0; DurabilityPercent: 0; DefensePercent: 0;
    PricePercent: 70; Rare: True)

    );

type
  TAffixes = class(TObject)
  private
    FSuffixName: array [TSuffixEnum] of string;
    FPrefixName: array [TPrefixEnum] of string;
    procedure FillEnumNames(const ATypeInfo: Pointer; const APrefix: string;
      var ANames: array of string);
  public
    constructor Create();
    function GetSuffixName(const SuffixEnum: TSuffixEnum): string;
    function GetPrefixName(const APrefixEnum: TPrefixEnum): string;
    function IsNegativePrefix(const APrefixEnum: TPrefixEnum): boolean;
    procedure DoSuffix(var AItem: Item);
    procedure DoPrefix(var AItem: Item);
    procedure DoCraft(const Effect: TEffect; const Index: UInt);
    function PrefixAmount: UInt;
    function SuffixAmount: UInt;
  end;

var
  Affixes: TAffixes = nil;

implementation

uses
  SysUtils,
  TypInfo,
  Math,
  Trollhunter.Terminal,
  Trollhunter.Game,
  Trollhunter.Helpers,
  Trollhunter.Item;

function TAffixes.PrefixAmount: UInt;
begin
  Result := Ord(High(TPrefixEnum)) + 1;
end;

function TAffixes.SuffixAmount: UInt;
begin
  Result := Ord(High(TSuffixEnum)) + 1;
end;

procedure TAffixes.FillEnumNames(const ATypeInfo: Pointer; const APrefix: string;
  var ANames: array of string);
var
  LIndex: integer;
begin
  for LIndex := Low(ANames) to High(ANames) do
    ANames[LIndex] := GetEnumName(ATypeInfo, LIndex).GetName(APrefix);
end;

constructor TAffixes.Create();
begin
  FillEnumNames(TypeInfo(TSuffixEnum), '', FSuffixName);
  FillEnumNames(TypeInfo(TPrefixEnum), 'pf', FPrefixName);
end;

procedure TAffixes.DoCraft(const Effect: TEffect; const Index: UInt);
begin
  case Effect of
    efCraftStr:
      Items.Index := Ord(TSuffixEnum(of_the_Brute)) + Index;
    efCraftDex:
      Items.Index := Ord(TSuffixEnum(of_the_Mongoose)) + Index;
    efCraftWil:
      Items.Index := Ord(TSuffixEnum(of_Focus)) + Index;
    efCraftPer:
      Items.Index := Ord(TSuffixEnum(of_Awareness)) + Index;
    efCraftAtr:
      Items.Index := Ord(TSuffixEnum(of_the_Sky)) + Index;
  end;
end;

procedure TAffixes.DoSuffix(var AItem: Item);
var
  SB: TSuffixBase;
  BT: TBonusType;
  Value: UInt;

  procedure SetLife(ABonusType: TBonusType);
  begin
    if (SB.Life.Min > 0) then
    begin
      Value := Math.EnsureRange(Items.GetBonus(AItem, ABonusType) +
        Math.RandomRange(SB.Life.Min, SB.Life.Max + 1), 1, UIntMax);
      Items.SetBonus(AItem, ABonusType, Value);
    end;
  end;

  procedure SetMana(ABonusType: TBonusType);
  begin
    if (SB.Mana.Min > 0) then
    begin
      Value := Math.EnsureRange(Items.GetBonus(AItem, ABonusType) +
        Math.RandomRange(SB.Mana.Min, SB.Mana.Max + 1), 1, UIntMax);
      Items.SetBonus(AItem, ABonusType, Value);
    end;
  end;

  procedure SetAtr(const ABType: TBonusType; const AMin, AMax: UInt);
  var
    Value: UInt;
  begin
    Value := Math.EnsureRange(Items.GetBonus(AItem, ABType) +
      Math.RandomRange(AMin, AMax + 1), 1, UIntMax);
    Items.SetBonus(AItem, ABType, Value);
  end;

begin
  SB := SuffixBase[TSuffixEnum(AItem.Identify)];
  case TSuffixEnum(AItem.Identify) of
    // Vision
    of_Radiance:
    begin
      Value := Items.GetBonus(AItem, btVis) + 1;
      Items.SetBonus(AItem, btVis, Value);
    end;
    of_the_Sun:
    begin
      Value := Items.GetBonus(AItem, btVis) + 2;
      Items.SetBonus(AItem, btVis, Value);
    end;
    // Healing
    of_Healing:
    begin

    end;
    // Oil
    of_Blacksmith .. of_Artisanship:
    begin
      // Cursed or Blessed
      // AItem.Effect := Math.RandomRange(tfCursed * 5, tfBlessed * 5 + 1);
      // Repair Durability
      // AItem.Durability := Math.RandomRange(SB.MaxDurability.Min,
      // SB.MaxDurability.Max + 1);
      // AItem.Value := Math.RandomRange(SB.MaxDurability.Min,
      // SB.MaxDurability.Max + 1);
    end;
    // Life
    of_Hale .. of_the_Eternal:
      SetLife(btLife);
    // Mana
    of_the_Novice .. of_the_Archon, of_the_Eternal_Wanderer .. of_Death:
      SetMana(btMana);
    // Life and Mana
    of_Harmony .. of_the_Unity:
    begin
      SetLife(btLife);
      SetMana(btMana);
    end;
    // Strength
    of_the_Brute .. of_the_Gods:
      SetAtr(btStr, SB.Strength.Min, SB.Strength.Max);
    // Dexterity
    of_the_Mongoose .. of_the_Jaguar:
      SetAtr(btDex, SB.Dexterity.Min, SB.Dexterity.Max);
    // Willpower
    of_Focus .. of_the_Mind:
      SetAtr(btWil, SB.Willpower.Min, SB.Willpower.Max);
    // Perception
    of_Awareness .. of_Omniscience:
      SetAtr(btPer, SB.Perception.Min, SB.Perception.Max);
    // Additional All Attributes
    of_the_Sky .. of_the_Infinite:
      for BT := btStr to btPer do
        SetAtr(BT, SB.Level.Min, SB.Level.Max);
    // Defense
    of_the_Shield .. of_the_Invincible:
    begin
      if (SB.Defense.Min > 0) then
        AItem.Defense := AItem.Defense + Math.EnsureRange(
          Math.RandomRange(SB.Defense.Min, SB.Defense.Max + 1), 1, UIntMax);
    end;
    // Damage
    of_the_Fang .. of_the_Oblivion:
    begin
      if (SB.Damage.MinDamage.Min > 0) then
        AItem.MinDamage := AItem.MinDamage +
          Math.EnsureRange(Math.RandomRange(SB.Damage.MinDamage.Min,
          SB.Damage.MinDamage.Max + 1), 1, UIntMax - 1);
      if (SB.Damage.MaxDamage.Min > 0) then
        AItem.MaxDamage := AItem.MaxDamage +
          Math.EnsureRange(Math.RandomRange(SB.Damage.MaxDamage.Min,
          SB.Damage.MaxDamage.Max + 1), 2, UIntMax);
    end;
    // Durability
    of_Craftsmanship .. of_Permanence:
    begin
      if (SB.MaxDurability.Min > 0) then
      begin
        AItem.MaxDurability :=
          AItem.MaxDurability + Math.EnsureRange(
          Math.RandomRange(SB.MaxDurability.Min, SB.MaxDurability.Max + 1), 1, UIntMax);
        case Game.Difficulty of
          dfEasy:
            AItem.Durability := AItem.MaxDurability;
          dfHell:
            AItem.Durability := Math.RandomRange(0, 5) + 1;
        end;
      end;
    end;
    // Replenish Life
    of_the_Lizard .. of_the_Phoenix:
      SetLife(btReLife);
    // Regeneration Mana
    of_Regeneration .. of_the_Flatworm:
      SetMana(btReMana);
    // Life After Each Kill
    of_Success .. of_Triumph:
      SetLife(btLifeAfEachKill);
    // Mana After Each Kill
    of_Absorption .. of_Consumption:
      SetMana(btManaAfEachKill);
    // Extra Gold from Monsters
    of_the_Thief .. of_Greed:
    begin
      Value := Math.RandomRange(SB.Value.Min, SB.Value.Max + 1);
      Items.SetBonus(AItem, btExtraGold, Value.InRange(ExtraGoldMax div 3));
    end;
    // Quiver Capacity
    of_the_Fletcher .. of_the_Marksman:
    begin
      Value := Math.RandomRange(SB.Value.Min, SB.Value.Max + 1);
      Items.SetBonus(AItem, btQuiverCap, Value.InRange(255));
      AItem.Value := Math.EnsureRange(AItem.Value + Value, 0,
        ItemBase[TItemEnum(AItem.ItemID)].Value + Value);
    end;
    // Wand Capacity
    of_the_Channeler .. of_the_Reservoir:
    begin
      Value := Math.RandomRange(SB.Value.Min, SB.Value.Max + 1);
      Items.SetBonus(AItem, btWandCap, Value.InRange(255));
      AItem.Value := Math.EnsureRange(AItem.Value + Value, 0,
        ItemBase[TItemEnum(AItem.ItemID)].Value + Value);
    end;
  end;
  // Effects
  AItem.Effects := SB.Effects;
  if (SB.Value.Min > 0) and not (TSuffixEnum(AItem.Identify) in
    [of_the_Fletcher .. of_the_Marksman, of_the_Channeler .. of_the_Reservoir]) then
  begin
    Value := Math.RandomRange(SB.Value.Min, SB.Value.Max + 1);
    AItem.Value := AItem.Value + Value.InRange(UIntMax);
  end;
  if (SB.PrmValue > 0) then
    AItem.Value := SB.PrmValue;
  // Price
  Trollhunter.Item.TItems.CalcItem(AItem);
end;

function TAffixes.GetSuffixName(const SuffixEnum: TSuffixEnum): string;
begin
  Result := FSuffixName[SuffixEnum];
end;

procedure TAffixes.DoPrefix(var AItem: Item);
var
  LDamagePercent, LDurabilityPercent, LDefensePercent, LDelta: integer;

  function GetDelta(const AValue: UInt; const APercent: integer;
  const AFloor: UInt): integer;
  begin
    Result := 0;
    if (APercent < 0) and (AValue <= AFloor) then
      Exit;
    Result := AValue * APercent div 100;
    if (Result = 0) and (APercent <> 0) then
      Result := Math.Sign(APercent);
  end;

begin
  LDamagePercent := PrefixBase[TPrefixEnum(AItem.Prefix)].DamagePercent;
  LDurabilityPercent := PrefixBase[TPrefixEnum(AItem.Prefix)].DurabilityPercent;
  LDefensePercent := PrefixBase[TPrefixEnum(AItem.Prefix)].DefensePercent;

  // Damage
  if (LDamagePercent <> 0) and ((AItem.MinDamage > 0) or (AItem.MaxDamage > 0)) then
  begin
    AItem.MinDamage := Math.EnsureRange(AItem.MinDamage +
      GetDelta(AItem.MinDamage, LDamagePercent, 1), 1, UIntMax - 1);
    AItem.MaxDamage := Math.EnsureRange(AItem.MaxDamage +
      GetDelta(AItem.MaxDamage, LDamagePercent, 2), 2, UIntMax);
  end;

  // Durability
  if (LDurabilityPercent <> 0) and (AItem.MaxDurability > 0) then
  begin
    LDelta := GetDelta(AItem.MaxDurability, LDurabilityPercent, 10);

    AItem.MaxDurability := Math.EnsureRange(AItem.MaxDurability +
      LDelta, 10, UIntMax);

    if LDurabilityPercent > 0 then
      AItem.Durability := AItem.MaxDurability
    else
      AItem.Durability := Math.EnsureRange(AItem.Durability + LDelta,
        1, AItem.MaxDurability);
  end;

  // Defense
  if (LDefensePercent <> 0) and (AItem.Defense > 0) then
    AItem.Defense := Math.EnsureRange(AItem.Defense +
      GetDelta(AItem.Defense, LDefensePercent, 1), 1, UIntMax);

  Trollhunter.Item.TItems.CalcItem(AItem);
end;

function TAffixes.GetPrefixName(const APrefixEnum: TPrefixEnum): string;
begin
  Result := FPrefixName[APrefixEnum];
end;

function TAffixes.IsNegativePrefix(const APrefixEnum: TPrefixEnum): boolean;
begin
  Result := (PrefixBase[APrefixEnum].DamagePercent < 0) or
    (PrefixBase[APrefixEnum].DurabilityPercent < 0) or
    (PrefixBase[APrefixEnum].DefensePercent < 0);
end;

initialization

  Affixes := TAffixes.Create;

finalization

  FreeAndNil(Affixes);

end.
