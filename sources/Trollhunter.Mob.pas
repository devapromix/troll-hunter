unit Trollhunter.Mob;

interface

uses
  Trollhunter.Types,
  Trollhunter.Game,
  Trollhunter.Map,
  Trollhunter.Entity,
  Trollhunter.Creature,
  Trollhunter.StatusEffect,
  Trollhunter.Item.Types;

type
  TMobRaceEnum = (mrAnimal, mrHumanoid, mrGoblinoid, mrDemon, mrUndead,
    mrElemental, mrGiant, mrPlant);

type
  TMobSize = (msTiny, msSmall, msMedium, msLarge, msHuge, msGargantuan,
    msColossal);

type
  TMobBase = record
    Symbol: char;
    Boss: boolean;
    Maps: set of TMapEnum;
    MaxLife: UInt;
    Level: UInt;
    PV: UInt;
    DV: UInt;
    MaxCount: UInt;
    Damage: TDamage;
    Color: cardinal;
    NPCShops: set of TShopEnum;
    NPCActions: set of TNPCActionEnum;
    StatusEffects: TSetOfStatusEffect;
    Trophy: TItemEnum;
  end;

type
  TMobEnum = (
    // Dark _Wood
    mbBig_Rat, mbSpiny_Frog, mbGiant_Gecko, mbJackal, mbBlack_Bear,
    mbGrizzly_Bear, mbAnaconda, mbWolf, mbHound,
    // Gray Cave
    mbKobold, mbBig_Kobold, mbRed_Kobold, mbGnoll, mbBasilisk, mbWisp, mbWorm,
    mbNaga, mbFire_Vortex,
    // Deep Cave
    mbScorpion, mbWasp, mbAnt, mbSoldier_Ant, mbScarab, mbBig_Spider,
    mbFire_Crab, mbDire_Wolf, mbPan, mbFaun,
    // Blood Cave
    mbGoblin, mbDark_Goblin, mbBlack_Goblin, mbHobgoblin, mbGargoyle, mbWarg,
    mbWerewolf, mbDraconian, mbOrc, mbOrc_Brute, mbOrc_Warrior, mbOrc_Warlord,
    // Drom
    mbZombie, mbOgre, mbMummy, mbGhoul, mbVampire, mbVulture, mbCyclops,
    mbSkeleton, mbWraith, mbLich, mbPhantom, mbTroll_Brute,
    // Dark _Wood (Bosses)
    mbBlack_Hound, mbGiant_Newt, mbIguana,
    // Gray Cave (Bosses)
    mbKobold_King, mbSwamp_Worm, mbGiant_Slug,
    // Deep Cave (Bosses)
    mbCentaur, mbSatyr, mbTitan,
    // Blood Cave (Bosses)
    mbHill_Giant, mbStone_Giant, mbTwo1Headed_Ogre,
    // Drom (Bosses)
    mbTroll_King,

    // NPC
    mbEldan_2the_magic_trader3, mbPetra_2the_trader3, mbBran_2the_blacksmith3,
    mbTarn_2the_tavern_owner3, mbSirius_2the_trader3, mbThor_2the_trader3,
    mbVirna_2the_healer3, mbArno_2the_arcane_trader3, mbGorn_2the_thief3,
    mbFenn_2the_pawnbroker3);



  // {Black Bear (B)}, {Grizzly Bear (B)}, {Big Rat (R)}
  // Black Viper (S), Ball Python (S), {Anaconda (S)},
  // {Jackal (J)}, {Hound (H)}, {Wolf (W)},
  // {Spiny Frog (F)}, Giant Toad (F), {Giant Newt (N)}, {Iguana (I)}, {Giant Gecko (G),}

  // {Kobold (K)}, {Big Kobold (K)}, {Red Kobold} (K), {Gnoll (G)}, {Basilisk (B)}
  // {Worm (W)}, {Swamp Worm (W)}, {Wisp (W)}, {Fire Vortex (V)}, {Giant Slug (S)}
  // {Naga (N)}, Greater Naga (N), Naga Warrior (N), Jelly (J), Acid Blob (B)

  // {Scorpion (S)}, {Wasp (W)}, {Pan (P)}, {Satyr (S)}, {Faun (F)}, {Centaur (C)},
  // {Ant (A)}, {Soldier Ant (A)}, {Scarab (S)}, {Fire Crab (C)}, {Big Spider (S)}

  // {Goblin (G)}, {Dark Goblin (G)}, {Black Goblin (G)}, {Gargoyle (G)}, {Warg (W)}
  // Air Elemental (E), Fire Elemental (E), Water Elemental (E), Earth Elemental (E),
  // {Orc (O)}, {Orc Warrior (O)}, {Orc Warlord (O)}, {Draconian (D)}, {Titan (T)}
  // {Hill Giant (G)}, {Stone Giant (G)}

  // {Mummy (M)}, {Ghoul (G)}, {Vampire (V)}, {Zombie (Z)}, {Skeleton (S)}, Burning Dead (d),
  // {Lich (L)}, {Phantom (P)},
  // Stone Golem (G), Fire Golem (G), Frost Golem (G),
  // {Ogre (O)}, {Two-Headed Ogre (O)}, {Cyclops (C)}, {Troll King (T)}

const
  MobBase: array [TMobEnum] of TMobBase = (
    // == Dark _Wood == //

    // Big Rat
    (Symbol: 'r'; Boss: False; Maps: [deDark_Wood]; MaxLife: 5; Level: 1; PV: 0;
    DV: 4; MaxCount: 9; Damage: (Min: 1; Max: 2; ); Color: $FF249988;
    NPCShops: []; NPCActions: []; StatusEffects: [seDiseased]; 
    Trophy: itmNone;
    ),
    // Spiny Frog
    (Symbol: 'f'; Boss: False; Maps: [deDark_Wood]; MaxLife: 7; Level: 1; PV: 0;
    DV: 5; MaxCount: 7; Damage: (Min: 1; Max: 3; ); Color: $FF33FF66;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased]; 
    Trophy: itmNone;
    ),
    // Giant Gecko
    (Symbol: 'g'; Boss: False; Maps: [deDark_Wood]; MaxLife: 8; Level: 1; PV: 2;
    DV: 6; MaxCount: 5; Damage: (Min: 2; Max: 3; ); Color: $FF993377;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seStunned, seBlinded]; 
    Trophy: itmNone;
    ),
    // Jackal
    (Symbol: 'j'; Boss: False; Maps: [deDark_Wood]; MaxLife: 9; Level: 1; PV: 4;
    DV: 7; MaxCount: 4; Damage: (Min: 2; Max: 3; ); Color: $FF9955FF;
    NPCShops: []; NPCActions: []; StatusEffects: []; Trophy: itmBig_Tooth; ),
    // Black Bear
    (Symbol: 'b'; Boss: False; Maps: [deDark_Wood]; MaxLife: 10; Level: 2;
    PV: 5; DV: 8; MaxCount: 1; Damage: (Min: 4; Max: 5; ); Color: $FF444444;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seAfraid, seArmor_Reduction]; 
    Trophy: itmNone;
    ),
    // Grizzly Bear
    (Symbol: 'b'; Boss: False; Maps: [deDark_Wood]; MaxLife: 14; Level: 2;
    PV: 5; DV: 9; MaxCount: 1; Damage: (Min: 2; Max: 5; ); Color: $FFAAAAAA;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seAfraid, seArmor_Reduction]; 
    Trophy: itmNone;
    ),
    // Anaconda
    (Symbol: 's'; Boss: False; Maps: [deDark_Wood]; MaxLife: 18; Level: 2;
    PV: 3; DV: 9; MaxCount: 1; Damage: (Min: 1; Max: 3; ); Color: $FF339955;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased, seDrunk]; 
    Trophy: itmNone;
    ),
    // Wolf
    (Symbol: 'w'; Boss: False; Maps: [deDark_Wood]; MaxLife: 22; Level: 3;
    PV: 4; DV: 10; MaxCount: 4; Damage: (Min: 2; Max: 4; ); Color: $FF666666;
    NPCShops: []; NPCActions: []; StatusEffects: []; Trophy: itmBig_Tooth; ),
    // Hound
    (Symbol: 'h'; Boss: False; Maps: [deDark_Wood]; MaxLife: 23; Level: 3;
    PV: 5; DV: 12; MaxCount: 3; Damage: (Min: 3; Max: 4; ); Color: $FFCC9988;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning]; Trophy: itmBig_Tooth; ),

    // == Gray Cave == //

    // Kobold
    (Symbol: 'k'; Boss: False; Maps: [deGray_Cave]; MaxLife: 25; Level: 3;
    PV: 5; DV: 12; MaxCount: 7; Damage: (Min: 1; Max: 4; ); Color: $FF777700;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust, seCursed]; 
    Trophy: itmNone;
    ),
    // Big Kobold
    (Symbol: 'k'; Boss: False; Maps: [deGray_Cave]; MaxLife: 25; Level: 3;
    PV: 6; DV: 12; MaxCount: 5; Damage: (Min: 2; Max: 4; ); Color: $FF777700;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust, seCursed]; 
    Trophy: itmNone;
    ),
    // Red Kobold
    (Symbol: 'k'; Boss: False; Maps: [deGray_Cave]; MaxLife: 30; Level: 3;
    PV: 7; DV: 13; MaxCount: 5; Damage: (Min: 3; Max: 4; ); Color: $FF777700;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBloodlust, seCursed]; 
    Trophy: itmNone;
    ),
    // Gnoll
    (Symbol: 'g'; Boss: False; Maps: [deGray_Cave]; MaxLife: 32; Level: 4;
    PV: 4; DV: 14; MaxCount: 3; Damage: (Min: 2; Max: 4; ); Color: $FF777700;
    NPCShops: []; NPCActions: []; StatusEffects: [seCursed]; 
    Trophy: itmNone;
    ),
    // Basilisk
    (Symbol: 'b'; Boss: False; Maps: [deGray_Cave]; MaxLife: 35; Level: 4;
    PV: 5; DV: 15; MaxCount: 1; Damage: (Min: 2; Max: 5; ); Color: $FF777700;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seStunned, seBurning, seAfraid,
    seDrunk]; 
    Trophy: itmNone;
    ),
    // Wisp
    (Symbol: 'w'; Boss: False; Maps: [deGray_Cave]; MaxLife: 38; Level: 4;
    PV: 5; DV: 16; MaxCount: 3; Damage: (Min: 2; Max: 3; ); Color: $FF777700;
    NPCShops: []; NPCActions: []; StatusEffects: [seBlinded, seDiseased]; 
    Trophy: itmNone;
    ),
    // Worm
    (Symbol: 'w'; Boss: False; Maps: [deGray_Cave]; MaxLife: 40; Level: 5;
    PV: 5; DV: 18; MaxCount: 3; Damage: (Min: 3; Max: 5; ); Color: $FF777700;
    NPCShops: []; NPCActions: []; StatusEffects: [seBlinded, seDiseased, seAfraid]; 
    Trophy: itmNone;
    ),
    // Naga
    (Symbol: 'n'; Boss: False; Maps: [deGray_Cave]; MaxLife: 42; Level: 5;
    PV: 7; DV: 18; MaxCount: 1; Damage: (Min: 3; Max: 5; ); Color: $FF7777CC;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seArmor_Reduction]; 
    Trophy: itmNone;
    ),
    // Fire Vortex
    (Symbol: 'v'; Boss: False; Maps: [deGray_Cave]; MaxLife: 43; Level: 5;
    PV: 9; DV: 20; MaxCount: 1; Damage: (Min: 4; Max: 5; ); Color: $FF299AFF;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBlinded]; 
    Trophy: itmNone;
    ),

    // == Deep Cave == //

    // Scorpion
    (Symbol: 's'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 45; Level: 5;
    PV: 10; DV: 21; MaxCount: 7; Damage: (Min: 3; Max: 5; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased, seAfraid, seDrunk]; 
    Trophy: itmNone;
    ),
    // Wasp
    (Symbol: 'w'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 48; Level: 5;
    PV: 5; DV: 21; MaxCount: 5; Damage: (Min: 4; Max: 5; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased, seDrunk]; 
    Trophy: itmNone;
    ),
    // Ant
    (Symbol: 'a'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 50; Level: 5;
    PV: 6; DV: 22; MaxCount: 9; Damage: (Min: 2; Max: 6; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased]; 
    Trophy: itmNone;
    ),
    // Soldier Ant
    (Symbol: 'a'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 55; Level: 6;
    PV: 9; DV: 22; MaxCount: 9; Damage: (Min: 2; Max: 7; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased]; 
    Trophy: itmNone;
    ),
    // Scarab
    (Symbol: 's'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 60; Level: 6;
    PV: 15; DV: 23; MaxCount: 7; Damage: (Min: 3; Max: 6; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased]; 
    Trophy: itmNone;
    ),
    // Big Spider
    (Symbol: 's'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 65; Level: 6;
    PV: 12; DV: 25; MaxCount: 4; Damage: (Min: 1; Max: 7; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased, seAfraid]; 
    Trophy: itmNone;
    ),
    // Fire Crab
    (Symbol: 's'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 70; Level: 7;
    PV: 25; DV: 26; MaxCount: 8; Damage: (Min: 3; Max: 5; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBlinded]; 
    Trophy: itmNone;
    ),
    // Dire Wolf
    (Symbol: 'w'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 70; Level: 7;
    PV: 10; DV: 26; MaxCount: 3; Damage: (Min: 6; Max: 7; ); Color: $FF888888;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seAfraid]; Trophy: itmBig_Tooth; ),
    // Pan
    (Symbol: 'p'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 72; Level: 7;
    PV: 10; DV: 28; MaxCount: 1; Damage: (Min: 7; Max: 8; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seCursed]; 
    Trophy: itmNone;
    ),
    // Faun
    (Symbol: 'f'; Boss: False; Maps: [deDeep_Cave]; MaxLife: 73; Level: 7;
    PV: 10; DV: 30; MaxCount: 1; Damage: (Min: 7; Max: 9; ); Color: $FF992233;
    NPCShops: []; NPCActions: []; StatusEffects: [seBlinded, seArmor_Reduction]; 
    Trophy: itmNone;
    ),

    // == Blood Cave == //

    // Goblin
    (Symbol: 'g'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 75; Level: 7;
    PV: 25; DV: 31; MaxCount: 9; Damage: (Min: 6; Max: 8; ); Color: $FF00AA00;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust, seCursed]; 
    Trophy: itmNone;
    ),
    // Dark Goblin
    (Symbol: 'g'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 75; Level: 7;
    PV: 30; DV: 32; MaxCount: 7; Damage: (Min: 7; Max: 9; ); Color: $FF116610;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust, seCursed]; 
    Trophy: itmNone;
    ),
    // Black Goblin
    (Symbol: 'g'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 78; Level: 7;
    PV: 45; DV: 32; MaxCount: 5; Damage: (Min: 8; Max: 10; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust, seCursed]; 
    Trophy: itmNone;
    ),
    // Hobgoblin
    (Symbol: 'g'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 75; Level: 7;
    PV: 50; DV: 33; MaxCount: 9; Damage: (Min: 7; Max: 10; ); Color: $FF55AA55;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust, seCursed]; 
    Trophy: itmNone;
    ),
    // Gargoyle
    (Symbol: 'g'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 80; Level: 7;
    PV: 100; DV: 34; MaxCount: 1; Damage: (Min: 8; Max: 10; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seBurning, seBlinded, seAfraid]; 
    Trophy: itmNone;
    ),
    // Warg
    (Symbol: 'w'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 82; Level: 8;
    PV: 30; DV: 35; MaxCount: 4; Damage: (Min: 9; Max: 11; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [seDiseased, seAfraid]; Trophy: itmBig_Tooth; ),
    // Werewolf
    (Symbol: 'w'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 90; Level: 8;
    PV: 35; DV: 35; MaxCount: 2; Damage: (Min: 10; Max: 12; ); Color: $FF777733;
    NPCShops: []; NPCActions: []; StatusEffects: [seDiseased, sePoisoned, seAfraid];
    Trophy: itmBig_Tooth; ),
    // Draconian
    (Symbol: 'd'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 85; Level: 8;
    PV: 50; DV: 35; MaxCount: 1; Damage: (Min: 10; Max: 14; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seBurning, seBloodlust, seAfraid]; 
    Trophy: itmNone;
    ),
    // Orc
    (Symbol: 'o'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 88; Level: 8;
    PV: 60; DV: 35; MaxCount: 5; Damage: (Min: 10; Max: 15; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust]; 
    Trophy: itmNone;
    ),
    // Orc Brute
    (Symbol: 'o'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 90; Level: 8;
    PV: 70; DV: 38; MaxCount: 5; Damage: (Min: 11; Max: 15; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust]; 
    Trophy: itmNone;
    ),
    // Orc Warrior
    (Symbol: 'o'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 90; Level: 9;
    PV: 80; DV: 39; MaxCount: 4; Damage: (Min: 11; Max: 15; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [seBloodlust]; 
    Trophy: itmNone;
    ),
    // Orc Warlord
    (Symbol: 'o'; Boss: False; Maps: [deBlood_Cave]; MaxLife: 90; Level: 9;
    PV: 30; DV: 40; MaxCount: 3; Damage: (Min: 11; Max: 15; ); Color: $FF445544;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBloodlust, seArmor_Reduction]; 
    Trophy: itmNone;
    ),

    // == Drom == //

    // Zombie
    (Symbol: 'z'; Boss: False; Maps: [deDrom]; MaxLife: 90; Level: 9; PV: 58;
    DV: 42; MaxCount: 9; Damage: (Min: 15; Max: 16; ); Color: $FF00BB00;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased]; 
    Trophy: itmNone;
    ),
    // Ogre
    (Symbol: 'o'; Boss: False; Maps: [deDrom]; MaxLife: 92; Level: 9; PV: 55;
    DV: 43; MaxCount: 3; Damage: (Min: 15; Max: 17; ); Color: $FF559977;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seBloodlust]; 
    Trophy: itmNone;
    ),
    // Mummy
    (Symbol: 'm'; Boss: False; Maps: [deDrom]; MaxLife: 95; Level: 9; PV: 50;
    DV: 44; MaxCount: 5; Damage: (Min: 15; Max: 17; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seDiseased]; 
    Trophy: itmNone;
    ),
    // Ghoul
    (Symbol: 'g'; Boss: False; Maps: [deDrom]; MaxLife: 97; Level: 10; PV: 65;
    DV: 44; MaxCount: 5; Damage: (Min: 12; Max: 16; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seBlinded, seBloodlust, seDrunk]; 
    Trophy: itmNone;
    ),
    // Vampire
    (Symbol: 'v'; Boss: False; Maps: [deDrom]; MaxLife: 98; Level: 10; PV: 45;
    DV: 45; MaxCount: 3; Damage: (Min: 14; Max: 18; ); Color: $FF773333;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBloodlust, seCursed, seDiseased,
    seArmor_Reduction]; 
    Trophy: itmNone;
    ),
    // Vulture
    (Symbol: 'v'; Boss: False; Maps: [deDrom]; MaxLife: 100; Level: 10; PV: 50;
    DV: 45; MaxCount: 2; Damage: (Min: 15; Max: 19; ); Color: $FFAA3333;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBloodlust, seCursed,
    seDiseased]; 
    Trophy: itmNone;
    ),
    // Cyclops
    (Symbol: 'c'; Boss: False; Maps: [deDrom]; MaxLife: 100; Level: 10; PV: 120;
    DV: 46; MaxCount: 1; Damage: (Min: 19; Max: 23; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seAfraid]; 
    Trophy: itmNone;
    ),
    // Skeleton
    (Symbol: 'c'; Boss: False; Maps: [deDrom]; MaxLife: 100; Level: 10; PV: 25;
    DV: 46; MaxCount: 9; Damage: (Min: 10; Max: 14; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [seDiseased]; 
    Trophy: itmNone;
    ),
    // Wraith
    (Symbol: 'w'; Boss: False; Maps: [deDrom]; MaxLife: 100; Level: 10; PV: 19;
    DV: 47; MaxCount: 9; Damage: (Min: 12; Max: 15; ); Color: $FF22FFFF;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBlinded, seCursed, seDiseased,
    seAfraid]; 
    Trophy: itmNone;
    ),
    // Lich
    (Symbol: 'l'; Boss: False; Maps: [deDrom]; MaxLife: 100; Level: 10; PV: 20;
    DV: 48; MaxCount: 1; Damage: (Min: 22; Max: 25; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [seBlinded, seCursed, seAfraid, seDrunk,
    seArmor_Reduction]; 
    Trophy: itmNone;
    ),
    // Phantom
    (Symbol: 'p'; Boss: False; Maps: [deDrom]; MaxLife: 100; Level: 10; PV: 10;
    DV: 49; MaxCount: 1; Damage: (Min: 23; Max: 30; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBlinded]; 
    Trophy: itmNone;
    ),
    // Troll Brute
    (Symbol: 't'; Boss: False; Maps: [deDrom]; MaxLife: 100; Level: 10; PV: 85;
    DV: 50; MaxCount: 1; Damage: (Min: 25; Max: 30; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seBloodlust]; Trophy: itmBig_Tooth; ),

    // == Bosses == //

    // Black Hound
    (Symbol: 'h'; Boss: True; Maps: [deDark_Wood]; MaxLife: 45; Level: 3;
    PV: 30; DV: 25; MaxCount: 1; Damage: (Min: 8; Max: 10; ); Color: $FFCC8899;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBlinded]; Trophy: itmBig_Tooth; ),
    // Giant Newt
    (Symbol: 'n'; Boss: True; Maps: [deDark_Wood]; MaxLife: 50; Level: 3;
    PV: 45; DV: 30; MaxCount: 1; Damage: (Min: 9; Max: 11; ); Color: $FF66DD99;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seStunned, seBlinded, seDiseased,
    seAfraid, seDrunk]; 
    Trophy: itmNone;
    ),
    // Iguana
    (Symbol: 'i'; Boss: True; Maps: [deDark_Wood]; MaxLife: 55; Level: 3;
    PV: 55; DV: 30; MaxCount: 1; Damage: (Min: 10; Max: 12; ); Color: $FF44FF77;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seBlinded, seDiseased, seDrunk]; 
    Trophy: itmNone;
    ),
    // Kobold King
    (Symbol: 'k'; Boss: True; Maps: [deGray_Cave]; MaxLife: 60; Level: 5;
    PV: 60; DV: 32; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: $FFAA77CC;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seBurning, seBloodlust, seCursed,
    seArmor_Reduction]; 
    Trophy: itmNone;
    ),
    // Swamp Worm
    (Symbol: 'w'; Boss: True; Maps: [deGray_Cave]; MaxLife: 63; Level: 5;
    PV: 80; DV: 35; MaxCount: 1; Damage: (Min: 12; Max: 18; ); Color: $FF6699BB;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seBlinded, seDiseased, seAfraid,
    seDrunk]; 
    Trophy: itmNone;
    ),
    // Giant Slug
    (Symbol: 's'; Boss: True; Maps: [deGray_Cave]; MaxLife: 67; Level: 5;
    PV: 90; DV: 38; MaxCount: 1; Damage: (Min: 14; Max: 20; ); Color: $FFCCAADD;
    NPCShops: []; NPCActions: []; StatusEffects: [sePoisoned, seBlinded, seDiseased, seAfraid,
    seDrunk]; 
    Trophy: itmNone;
    ),
    // Centaur
    (Symbol: 'c'; Boss: True; Maps: [deDeep_Cave]; MaxLife: 70; Level: 7;
    PV: 55; DV: 40; MaxCount: 1; Damage: (Min: 18; Max: 23; ); Color: $FF77CCAA;
    NPCShops: []; NPCActions: []; StatusEffects: [seAfraid]; 
    Trophy: itmNone;
    ),
    // Satyr
    (Symbol: 's'; Boss: True; Maps: [deDeep_Cave]; MaxLife: 75; Level: 7;
    PV: 45; DV: 45; MaxCount: 1; Damage: (Min: 20; Max: 25; ); Color: $FF3388AA;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBlinded]; 
    Trophy: itmNone;
    ),
    // Titan
    (Symbol: 't'; Boss: True; Maps: [deDeep_Cave]; MaxLife: 95; Level: 8;
    PV: 150; DV: 48; MaxCount: 1; Damage: (Min: 22; Max: 25; ); Color: $FFAABB77;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seBurning, seAfraid]; 
    Trophy: itmNone;
    ),
    // Hill Giant
    (Symbol: 'g'; Boss: True; Maps: [deBlood_Cave]; MaxLife: 96; Level: 9;
    PV: 160; DV: 50; MaxCount: 1; Damage: (Min: 23; Max: 25; ); Color: $FF2233FF;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seBurning, seAfraid]; 
    Trophy: itmNone;
    ),
    // Stone Giant
    (Symbol: 'g'; Boss: True; Maps: [deBlood_Cave]; MaxLife: 99; Level: 9;
    PV: 180; DV: 54; MaxCount: 1; Damage: (Min: 24; Max: 25; ); Color: $FF22FF33;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seAfraid]; 
    Trophy: itmNone;
    ),
    // Two-Headed Ogre
    (Symbol: 'o'; Boss: True; Maps: [deBlood_Cave]; MaxLife: 100; Level: 10;
    PV: 190; DV: 57; MaxCount: 1; Damage: (Min: 25; Max: 30; ); Color: $FF223333;
    NPCShops: []; NPCActions: []; StatusEffects: [seStunned, seBloodlust, seAfraid,
    seArmor_Reduction]; 
    Trophy: itmNone;
    ),
    // Troll King
    (Symbol: 't'; Boss: True; Maps: [deDrom]; MaxLife: 200; Level: 15; PV: 200;
    DV: 60; MaxCount: 1; Damage: (Min: 50; Max: 75; ); Color: $FFDD7711;
    NPCShops: []; NPCActions: []; StatusEffects: [seBurning, seBloodlust, seAfraid,
    seArmor_Reduction]; Trophy: itmBig_Tooth; ),

    // == NPC == //

    // Magic Trader
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: clBlue;
    NPCShops: [shScrolls, shMana, shJewelry]; NPCActions: [naSellRunes];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Armor Trader
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: clWhite;
    NPCShops: [shHelms, shGloves, shBoots]; NPCActions: [];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Blacksmith
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: clRed;
    NPCShops: [shSmith]; NPCActions: [naRepair, naIdentify];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Tavern Owner
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; );
    Color: clLightYellow; NPCShops: [shFoods, shTavern]; NPCActions: [naSellFood];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Armor, Shields, Weapons and Sell Trader
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; );
    Color: clLightestGreen; NPCShops: [shArmors, shShields, shWeapons];
    NPCActions: [naSell];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Bows and Quivers Trader
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; );
    Color: clLightBlue; NPCShops: [shBows, shQuivers]; NPCActions: [naBuyArrows];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Healer
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: clGreen;
    NPCShops: [shHealer]; NPCActions: [naHeal, naSellPotions];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Arcane Trader
    (Symbol: '@'; Boss: False; Maps: [deDark_Wood]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: clBlue;
    NPCShops: [shStaves, shWands, shBooks]; NPCActions: [naSellMagic];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // Weapon Trader (Cellar)
    (Symbol: '@'; Boss: False; Maps: [deGray_Cave]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: clLightRed;
    NPCShops: [shDaggers, shVenoms]; NPCActions: [naSellVenoms];
    StatusEffects: [];
    Trophy: itmNone;
    ),

    // General Buyer (Cellar)
    (Symbol: '@'; Boss: False; Maps: [deGray_Cave]; MaxLife: 100; Level: 10;
    PV: 50; DV: 50; MaxCount: 1; Damage: (Min: 10; Max: 15; ); Color: clLightGray;
    NPCShops: [shGem]; NPCActions: [naSell, naSellGems];
    StatusEffects: [];
    Trophy: itmNone;
    ));

type
  TForce = (fcAlly, fcEnemy, fcNPC);

type
  TMob = class(TCreature)
  private
    FID: UInt;
    FForce: TForce;
    Maps: TMapEnum;
    Boss: boolean;
    FColor: cardinal;
    FAlive: boolean;
    function GetVision: UInt;
  public
    constructor Create();
    destructor Destroy; override;
    procedure Add(AZ: TMapEnum; AX: Int = -1; AY: Int = -1; AID: Int = -1;
      AForce: TForce = fcEnemy);
    procedure AddNPC(AX, AY: UInt; AZ: TMapEnum; ANPCID: UInt);
    procedure Process;
    procedure Render(AX, AY: UInt);
    procedure Walk(AX, AY: UInt; PX: UInt = 0; PY: UInt = 0);
    procedure Attack;
    procedure Defeat;
    procedure DropItems;
    property ID: UInt read FID write FID;
    property Force: TForce read FForce write FForce;
    property Color: cardinal read FColor;
    property Vision: UInt read GetVision;
    property Alive: boolean read FAlive write FAlive;
    property MapZone: TMapEnum read Maps;
  end;

type
  TMobs = class(TEntity)
  private
    FMobName: array [TMobEnum] of string;
    FMob: array of TMob;
    function GetMob(I: Int): TMob;
    procedure SetMob(I: Int; const Value: TMob);
    function GetName(I: TMobEnum): string;
    function ChMob(I: Int; AX, AY: UInt): boolean;
  public
    constructor Create();
    destructor Destroy; override;
    procedure Add(AZ: TMapEnum; AX: Int = -1; AY: Int = -1;
      AForce: TForce = fcEnemy; AID: Int = -1);
    procedure AddGroup(const AZ: TMapEnum); overload;
    procedure AddGroup(const AZ: TMapEnum; const AMobEnum: TMobEnum;
      const ACount: UInt); overload;
    function Count: Int;
    procedure Process;
    procedure Render(AX, AY: UInt);
    function GetFreeTile(AX, AY: UInt): boolean;
    function GetIndex(AX, AY: UInt): Int;
    property Mob[I: Int]: TMob read GetMob write SetMob;
    property Name[I: TMobEnum]: string read GetName;
  end;

type
  TGetXYVal = function(X, Y: Int): boolean; stdcall;

var
  Mobs: TMobs = nil;

implementation

uses
  Math,
  SysUtils,
  TypInfo,
  Trollhunter.Terminal,
  Trollhunter.Talent,
  Trollhunter.Player,
  Trollhunter.UI.Log,
  Trollhunter.Item,
  Trollhunter.Skill,
  Trollhunter.Statistic,
  Trollhunter.Attribute,
  Trollhunter.PathFind,
  Trollhunter.Quest,
  Trollhunter.Helpers;

const
  MobWalkableTiles = FreeTiles + [tePortal, teTownPortal];

function MyCallback(X, Y: Int): boolean; stdcall;
begin
  Result := (Map.GetTileEnum(X, Y, Map.Current) in MobWalkableTiles);
end;

{ TMob }

procedure TMob.AddNPC(AX, AY: UInt; AZ: TMapEnum; ANPCID: UInt);
begin
  Self.Clear;
  X := AX;
  Y := AY;
  Maps := AZ;
  ID := ANPCID;
  Boss := False;
  Alive := True;
  Force := fcNPC;
  Attributes.SetValue(atMaxLife, 100);
  Self.Fill;
end;

function ChMapTile(AMobID, AX, AY: UInt; AZ: TMapEnum): boolean;
begin
  Result := (Map.GetTileEnum(AX, AY, AZ) in SpawnTiles) and (Player.X <> AX) and
    (Player.Y <> AY) and Mobs.GetFreeTile(AX, AY) and
    (AZ in MobBase[TMobEnum(AMobID)].Maps);
end;

procedure TMob.Add(AZ: TMapEnum; AX: Int = -1; AY: Int = -1; AID: Int = -1;
  AForce: TForce = fcEnemy);
var
  I, V, FX, FY: UInt;
begin
  I := 0;
  repeat
    if (AID >= 0) then
      ID := AID
    else
      ID := Math.RandomRange(0, Ord(mbTroll_King) + 1);
    if (AX >= 0) then
      FX := AX
    else
      FX := Math.RandomRange(1, UIntMax - 1);
    if (AY >= 0) then
      FY := AY
    else
      FY := Math.RandomRange(1, UIntMax - 1);
    if (AForce <> fcEnemy) then
      Break;
    if (I >= UIntMax) then
      Exit;
    Inc(I);
  until ChMapTile(ID, FX, FY, AZ);
  if (MobBase[TMobEnum(ID)].Boss and IsBoss) then
  begin
    Add(AZ);
    Exit;
  end;
  X := FX;
  Y := FY;
  Self.Clear;
  Maps := AZ;
  Boss := False;
  Alive := True;
  Force := AForce;
  StatusEffects.Modify(seSleeping, 1);
  // Color
  FColor := MobBase[TMobEnum(ID)].Color;
  // Life
  V := Game.EnsureRange(IfThen(MobBase[TMobEnum(ID)].Boss,
    (MobBase[TMobEnum(ID)].Level + Ord(Game.Difficulty)) * 25, 0), UIntMax);
  Attributes.SetValue(atMaxLife, Math.RandomRange(MobBase[TMobEnum(ID)].MaxLife +
    V, MobBase[TMobEnum(ID)].MaxLife + (Ord(Game.Difficulty) *
    MobBase[TMobEnum(ID)].Level) + V));
  Self.Fill;
  // DV
  V := MobBase[TMobEnum(ID)].DV + (Ord(Game.Difficulty) * 5);
  Attributes.SetValue(atDV, Math.EnsureRange(Math.RandomRange(V - 10, V + 10),
    5, DVMax - 10));
  // PV
  V := MobBase[TMobEnum(ID)].PV + (Ord(Game.Difficulty) * 10);
  Attributes.SetValue(atPV, Game.EnsureRange(Math.RandomRange(V, V * 2), PVMax - 10));
  // Boss
  if MobBase[TMobEnum(ID)].Boss then
  begin
    if Mode.Wizard then
      Game.Log(Format('%s [%d:%d:%d]', [Mobs.GetName(TMobEnum(ID)),
        X, Y, Ord(AZ)]));
    Boss := True;
    IsBoss := True;
    // PV
    Attributes.SetValue(atPV,
      Math.EnsureRange(Math.RandomRange(Attributes.Attrib[atPV].Value,
      Attributes.Attrib[atPV].Value + (MobBase[TMobEnum(ID)].Level *
      Ord(Game.Difficulty))), Attributes.Attrib[atPV].Value, PVMax - 10));
  end;
end;

procedure TMob.Attack;
var
  The: string;
  Dam: UInt;
  L: UInt;

  procedure Miss();
  begin
    // Miss
    MsgLog.Add(Format('%s misses you.', [The]));
    // MsgLog.Add(Format(_('%s hits you, but your armor protects you.'), [The]));
  end;

begin
  if IsDead or Player.IsDead or (Force <> fcEnemy) then
    Exit;
  The := GetCapit(GetDescThe(Mobs.GetName(TMobEnum(ID))));
  if StatusEffects.IsStatusEffect(seBlinded) and (Random(2) = 0) then
  begin
    Miss();
    Exit;
  end;
  if (Player.Attributes.Attrib[atDV].Value < Math.RandomRange(0, 100)) then
  begin
    Game.ShowEffects := False;

    // Bloodlust (10%)
    if (seBloodlust in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 10) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(L + 5, L + 15), UIntMax);
      StatusEffects.Modify(seBloodlust, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s feel lust for blood (%d).',
        StatusEffects.GetColor(seBloodlust)), [The, Dam]));
      Exit;
    end;

    // Drunk (5%)
    if (seDrunk in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 20) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Math.RandomRange(7, L + 10);
      Player.StatusEffects.Modify(seBlinded, Dam);
      MsgLog.Add(Format(Terminal.Colorize('You are drunk (%d).',
        StatusEffects.GetColor(seDrunk)), [Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Blinded (5%)
    if (seBlinded in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 20) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Math.RandomRange(1, L);
      Player.StatusEffects.Modify(seBlinded, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s blinded you (%d).',
        StatusEffects.GetColor(seBlinded)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Stunned (5%)
    if (seStunned in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 20) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(1, L), UIntMax);
      Player.StatusEffects.Modify(seStunned, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s is stuns you (%d).',
        StatusEffects.GetColor(seStunned)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Weak (20%)
    if (seWeak in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 5) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(10, L * 10), UIntMax);
      Player.StatusEffects.Modify(seWeak, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s has weakened you (%d).',
        StatusEffects.GetColor(seWeak)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Diseased (20%)
    if (seDiseased in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 5) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(L * (Ord(Game.Difficulty) + 5),
        L * (Ord(Game.Difficulty) + 9)), UIntMax);
      if MobBase[TMobEnum(ID)].Boss then
        Dam := Game.EnsureRange(Dam * 3, UIntMax);
      Player.StatusEffects.Modify(seDiseased, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s has infected you (%d).',
        StatusEffects.GetColor(seDiseased)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Poisoned (10%)
    if (sePoisoned in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 10) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(L * 5, L * 15), UIntMax);
      Player.StatusEffects.Modify(sePoisoned, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s is poisoning you (%d).',
        StatusEffects.GetColor(sePoisoned)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Afraid (10%)
    if (seAfraid in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 10) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(L * 10, L * 20), UIntMax);
      Player.StatusEffects.Modify(seAfraid, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s scared you (%d).',
        StatusEffects.GetColor(seAfraid)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Armor Reduction (10%)
    if (seArmor_Reduction in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 10) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(L * 3, L * 7), UIntMax);
      Player.StatusEffects.Modify(seArmor_Reduction, Dam);
      // MsgLog.Add(Format(Terminal.Colorize(_('%s scared you (%d).'), StatusEffects.GetColor(abArmor_Reduction)), [The, Dam]));
      Game.ShowEffects := True;
      Player.Calc;
      Exit;
    end;
    // Cursed (10%)
    if (seCursed in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 10) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(L * (Ord(Game.Difficulty) + 3),
        L * (Ord(Game.Difficulty) + 5)), UIntMax);
      if MobBase[TMobEnum(ID)].Boss then
        Dam := Game.EnsureRange(Dam * 3, UIntMax);
      Player.StatusEffects.Modify(seCursed, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s has cursed you (%d).',
        StatusEffects.GetColor(seCursed)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Burning (5%)
    if (seBurning in MobBase[TMobEnum(ID)].StatusEffects) and
      (Math.RandomRange(0, 20) = 0) then
    begin
      L := MobBase[TMobEnum(ID)].Level;
      Dam := Game.EnsureRange(Math.RandomRange(L + 2, L + 5), UIntMax);
      Player.StatusEffects.Modify(seBurning, Dam);
      MsgLog.Add(Format(Terminal.Colorize('%s has burnt you (%d).',
        StatusEffects.GetColor(seBurning)), [The, Dam]));
      Game.ShowEffects := True;
      Exit;
    end;
    // Attack
    Dam := Game.EnsureRange(RandomRange(MobBase[TMobEnum(ID)].Damage.Min +
      Ord(Game.Difficulty), MobBase[TMobEnum(ID)].Damage.Max +
      (Ord(Game.Difficulty) * 3)), UIntMax);
    // StatusEffects
    if StatusEffects.IsStatusEffect(seBloodlust) then
      Inc(Dam, (Dam div 3));
    if StatusEffects.IsStatusEffect(seWeak) then
      Dec(Dam, Dam div 3);
    // PV
    Dam := GetRealDamage(Dam, Player.Attributes.Attrib[atPV].Value);
    if (Dam = 0) then
    begin
      Miss();
      Exit;
    end;
    // Damage
    Dam := Player.AbsorbManaShieldDamage(Dam);
    if (Dam > 0) then
    begin
      Player.BreakStealth;
      Player.Attributes.Modify(atLife, -Dam);
      MsgLog.Add(Format('%s hits you (%d).', [The, Dam]));
      if (Dam >= Max(1, Player.Attributes.Attrib[atMaxLife].Value div 10)) and
        not Player.IsDead and (RandomRange(0, 10) = 0) then
        Player.Skills.DoSkillChance(skToughness, 90);
    end;
    if (((Math.RandomRange(0, 9 - Ord(Game.Difficulty)) = 0) and
      not Mode.Wizard)) then
      Player.BreakItem();
    if Player.IsDead then
      Player.Defeat(Mobs.GetName(TMobEnum(ID)));
  end
  else
    Miss();
end;

constructor TMob.Create;
begin
  inherited;
end;

procedure TMob.Defeat;
var
  S, The: string;
  V: UInt;
begin
  // Quests
  Quests.DoQuest(qtKillMobs, FID);
  Self.Alive := False;
  The := GetDescThe(Mobs.GetName(TMobEnum(ID)));
  case Math.RandomRange(0, 2) of
    0:
      S := Format('You kill %s.', [The]);
    else
      S := Format('%s dies.', [GetCapit(The)]);
  end;
  if Boss then
    S := Terminal.Colorize(S, clAlarm);
  MsgLog.Add(S);
  Player.Statictics.Inc(stKills);

  // Mana and Life After Each Kill
  V := Player.Attributes.Attrib[atLifeAfEachKill].Value.InRange(LifeAEKMax);
  if (V > 0) then
    Player.Attributes.Modify(atLife, V);
  V := Player.Attributes.Attrib[atManaAfEachKill].Value.InRange(ManaAEKMax);
  if (V > 0) then
    Player.Attributes.Modify(atMana, V);
  if Boss then
    V := 25
  else
    V := 1;
  Player.Statictics.Inc(stScore, MobBase[TMobEnum(ID)].Level * V);
  Self.DropItems;
  // Boss
  if (Boss and (Map.Current = FinalDungeon) and (TMobEnum(ID) = mbTroll_King)) then
  begin
    if not Mode.Wizard then
      Game.Won := True;
    MsgLog.Add(Terminal.Colorize('You have won!!!', clAlarm));
    Player.Statictics.Inc(stScore, 2000);
    Game.Screenshot := Terminal.GetTextScreenshot();
  end;
end;

destructor TMob.Destroy;
begin

  inherited;
end;

procedure TMob.DropItems;
const
  CTrophyChance = 10;
begin
  // Add Loot
  Items.Loot(Self.X, Self.Y, Boss);
  // Gold Finder Talent
  if (Player.Talents.GetLevel(tlGold_Finder) > 0) and
    (Math.RandomRange(0, 99) < Player.Talents.GetLevel(tlGold_Finder) * 5) then
    Items.Loot(Self.X, Self.Y, itmGold);
  // Trophy
  if (MobBase[TMobEnum(ID)].Trophy <> itmNone) and
    (Math.RandomRange(0, 100) < CTrophyChance) then
    Items.Loot(Self.X, Self.Y, MobBase[TMobEnum(ID)].Trophy);
  // Corpse
  if Game.LCorpses then
    Items.Loot(Self.X, Self.Y, itmCorpse);
end;

function TMob.GetVision: UInt;
begin
  if StatusEffects.IsStatusEffect(seBlinded) then
    Exit(1);
  Result := EnsureRange(VisionMax - (Player.Skills.Skill[skStealth].Value div 6),
    3, VisionMax);
end;

procedure TMob.Process;
var
  The: string;
  LWasSlowed: Boolean;

  procedure PerformAction;
  var
    NX, NY: Int;
    Dist: UInt;
    LSkipMove: Boolean;
  begin
    if (Force = fcNPC) then
      Exit;
    if Player.StatusEffects.IsStatusEffect(seStealth) then
      Exit;
    Dist := GetDist(Player.X, Player.Y);
    if (Dist > GetVision) then
      Exit;
    if StatusEffects.IsStatusEffect(seSleeping) then
    begin
      if (Math.RandomRange(0, 100) <= 15) then
      begin
        StatusEffects.StatusEffect[seSleeping] := 0;
        if (Player.Attributes.Attrib[atPer].Value > Math.RandomRange(0, 100)) then
        begin
          The := GetCapit(GetDescThe(Mobs.GetName(TMobEnum(ID))));
          MsgLog.Add(Format('%s notices you!', [The]));
        end;
      end;
      Exit;
    end;
    if (Dist <= 2) and Player.IsRest then
      Player.IsRest := False;
    LSkipMove := StatusEffects.IsStatusEffect(seSlowed) and
      Odd(StatusEffects.StatusEffect[seSlowed]);
    if LSkipMove then
      Exit;
    NX := 0;
    NY := 0;
    if not PathFind(UIntMax + 1, UIntMax + 1, X, Y, Player.X, Player.Y,
      @MyCallback, NX, NY) then
      Exit;
    if (NX = Int(Player.X)) and (NY = Int(Player.Y)) then
      Self.Attack()
    else if Mobs.GetFreeTile(NX, NY) then
    begin
      X := NX;
      Y := NY;
    end
    else
      Self.Walk(X, Y, Player.X, Player.Y);
  end;

begin
  if not Alive then
    Exit;
  if IsDead then
  begin
    Defeat;
    Exit;
  end;
  LWasSlowed := StatusEffects.IsStatusEffect(seSlowed);
  PerformAction;
  OnTurn();
  if LWasSlowed and not StatusEffects.IsStatusEffect(seSlowed) and
    Map.InView(X, Y) and Map.GetFOV(X, Y) and
    (Player.GetDist(X, Y) <= Player.Vision) then
  begin
    The := GetCapit(GetDescThe(Mobs.GetName(TMobEnum(ID))));
    MsgLog.Add(Format('The slowing effect fades from %s.', [The]));
  end;
  if IsDead then
    Defeat;
end;

procedure TMob.Render(AX, AY: UInt);
var
  C: char;
begin
  if not Map.InView(X, Y) or (not Mode.Wizard and not Map.GetFOV(X, Y)) then
    Exit;
  if not Mode.Wizard and (Player.GetDist(X, Y) > Player.Vision) then
    Exit;
  C := MobBase[TMobEnum(ID)].Symbol;
  if (Self.Boss) then
    C := Chr(Ord(C) - 32);
  if Player.Look then
    Terminal.Print(X - Player.X + AX + View.Left,
      Y - Player.Y + AY + View.Top, C, Color)
  else if Self.Force = fcEnemy then
    Terminal.Print(X - Player.X + AX + View.Left, Y - Player.Y + AY + View.Top,
      C, Color, clBkMob)
  else
    Terminal.Print(X - Player.X + AX + View.Left, Y - Player.Y + AY + View.Top,
      C, Color, clBkPlayer);
end;

procedure TMob.Walk(AX, AY: UInt; PX: UInt = 0; PY: UInt = 0);
var
  NX, NY: shortint;
  FX, FY: UInt;
begin
  NX := 0;
  NY := 0;

  if (AX < PX) then
  begin
    case Math.RandomRange(0, 4) of
      0:
      begin
        NY := -1;
      end;
      1:
      begin
        NY := +1;
      end;
      2:
      begin
        NX := +1;
        NY := -1;
      end;
      3:
      begin
        NX := +1;
        NY := +1;
      end;
    end;
  end;
  if (AX > PX) then
  begin
    case Math.RandomRange(0, 4) of
      0:
      begin
        NY := -1;
      end;
      1:
      begin
        NY := +1;
      end;
      2:
      begin
        NX := -1;
        NY := +1;
      end;
      3:
      begin
        NX := -1;
        NY := -1;
      end;
    end;
  end;

  if (AY < PY) then
  begin
    case Math.RandomRange(0, 4) of
      0:
      begin
        NX := +1;
      end;
      1:
      begin
        NX := -1;
      end;
      2:
      begin
        NX := -1;
        NY := +1;
      end;
      3:
      begin
        NX := +1;
        NY := +1;
      end;
    end;
  end;
  if (AY > PY) then
  begin
    case Math.RandomRange(0, 4) of
      0:
      begin
        NX := +1;
      end;
      1:
      begin
        NX := -1;
      end;
      2:
      begin
        NX := -1;
        NY := -1;
      end;
      3:
      begin
        NX := +1;
        NY := -1;
      end;
    end;
  end;

  FX := Map.EnsureRange(X + NX);
  FY := Map.EnsureRange(Y + NY);
  if Mobs.GetFreeTile(FX, FY) and (Map.GetTileEnum(FX, FY, Map.Current) in
    MobWalkableTiles) then
  begin
    X := FX;
    Y := FY;
  end;
end;

{ TMobs }

procedure TMobs.Add(AZ: TMapEnum; AX: Int = -1; AY: Int = -1;
  AForce: TForce = fcEnemy; AID: Int = -1);
var
  I: Int;

  procedure AddMob();
  begin
    FMob[I].Add(AZ, AX, AY, AID, AForce);
  end;

begin
  for I := 0 to Self.Count - 1 do
    if not FMob[I].Alive then
    begin
      AddMob();
      Exit;
    end;
  SetLength(FMob, Length(FMob) + 1);
  I := Length(FMob) - 1;
  FMob[I] := TMob.Create;
  AddMob();
end;

procedure TMobs.AddGroup(const AZ: TMapEnum);
var
  ID, FX, FY, FCount: UInt;
  I: Int;
begin
  repeat
    ID := Math.RandomRange(0, Ord(mbTroll_King) + 1);
    repeat
      FX := Math.RandomRange(1, UIntMax - 1);
      FY := Math.RandomRange(1, UIntMax - 1);
      if (Ord(AZ) > 0) then
        Break;
    until (Player.GetDist(FX, FY) > 50);
  until ChMapTile(ID, FX, FY, AZ);
  FCount := MobBase[TMobEnum(ID)].MaxCount;
  FCount := Math.EnsureRange(Math.RandomRange(FCount div 2, FCount), 1, FCount);
  if (FCount > 1) then
    FCount := Math.RandomRange(FCount, FCount + (Ord(Game.Difficulty) * 2));
  for I := 1 to FCount do
  begin
    repeat
      FX := Math.EnsureRange(FX + (RandomRange(0, 3) - 1), 1, UIntMax - 1);
      FY := Math.EnsureRange(FY + (RandomRange(0, 3) - 1), 1, UIntMax - 1);
    until ChMapTile(ID, FX, FY, AZ);
    Self.Add(AZ, FX, FY, fcEnemy, ID);
  end;
end;

procedure TMobs.AddGroup(const AZ: TMapEnum; const AMobEnum: TMobEnum;
  const ACount: UInt);
var
  ID, FX, FY: Int;
  FCount: UInt;
begin
  ID := Ord(AMobEnum);
  repeat
    FX := Math.RandomRange(1, UIntMax - 1);
    FY := Math.RandomRange(1, UIntMax - 1);
    if (Ord(AZ) > 0) then
      Break;
  until (Player.GetDist(FX, FY) > 50) and ChMapTile(ID, FX, FY, AZ);
  FCount := 0;
  if Mode.Wizard then
    MsgLog.Add(Format('%dx%d', [FX, FY]));
  while (FCount < ACount) do
  begin
    repeat
      FX := Math.EnsureRange(FX + (RandomRange(0, 3) - 1), 1, UIntMax - 1);
      FY := Math.EnsureRange(FY + (RandomRange(0, 3) - 1), 1, UIntMax - 1);
    until ChMapTile(ID, FX, FY, AZ);
    Self.Add(AZ, FX, FY, fcEnemy, ID);
    Inc(FCount);
  end;
end;

function TMobs.Count: Int;
begin
  Result := Length(FMob);
end;

constructor TMobs.Create;
var
  I: TMobEnum;
  P: Pointer;
  S: string;
begin
  SetLength(FMob, 0);
  P := TypeInfo(TMobEnum);
  for I := Low(TMobEnum) to High(TMobEnum) do
  begin
    S := GetEnumName(P, Ord(I)).GetName('mb');
    S := StringReplace(S, '1', '-', [rfReplaceAll]);
    S := StringReplace(S, '2', '(', [rfReplaceAll]);
    S := StringReplace(S, '3', ')', [rfReplaceAll]);
    FMobName[I] := S;
  end;
end;

destructor TMobs.Destroy;
var
  I: Int;
begin
  for I := 0 to Count - 1 do
    FreeAndNil(FMob[I]);
  inherited;
end;

function TMobs.ChMob(I: Int; AX, AY: UInt): boolean;
begin
  with FMob[I] do
    Result := Alive and (Maps = Map.Current) and (AX = X) and (AY = Y);
end;

function TMobs.GetFreeTile(AX, AY: UInt): boolean;
var
  I: Int;
begin
  Result := True;
  for I := 0 to Count - 1 do
    if ChMob(I, AX, AY) then
    begin
      Result := False;
      Exit;
    end;
end;

function TMobs.GetIndex(AX, AY: UInt): Int;
var
  I: Int;
begin
  Result := -1;
  for I := 0 to Count - 1 do
    if ChMob(I, AX, AY) then
    begin
      Result := I;
      Exit;
    end;
end;

function TMobs.GetMob(I: Int): TMob;
begin
  Result := FMob[I];
end;

procedure TMobs.Process;
var
  I: Int;
begin
  if (Count > 0) then
    for I := 0 to Count - 1 do
      if FMob[I].Alive and (FMob[I].Maps = Map.Current) then
        FMob[I].Process;
end;

procedure TMobs.Render(AX, AY: UInt);
var
  I: Int;
begin
  if (Count > 0) then
    for I := 0 to Count - 1 do
      if FMob[I].Alive and (FMob[I].Maps = Map.Current) then
        FMob[I].Render(AX, AY);
end;

procedure TMobs.SetMob(I: Int; const Value: TMob);
begin
  FMob[I] := Value;
end;

function TMobs.GetName(I: TMobEnum): string;
begin
  Result := FMobName[I];
end;

initialization

  Mobs := TMobs.Create;

finalization

  FreeAndNil(Mobs);

end.
