unit Trollhunter.Item;

interface

uses
  Trollhunter.Types,
  Trollhunter.Item.Types,
  Trollhunter.Player.Types,
  Trollhunter.Item.Common,
  Trollhunter.Game,
  Trollhunter.Map,
  Trollhunter.Player,
  Trollhunter.Effect,
  Trollhunter.Entity,
  Trollhunter.Creature,
  Trollhunter.Spell;

type
  TItemBase = record
    Symbol: char;
    ItemType: TItemType;
    SlotType: TSlotType;
    MaxStack: UInt;
    MaxDurability: UInt;
    Level: UInt;
    Defense: TMinMax;
    Damage: TBaseDamage;
    Price: UInt;
    Color: cardinal;
    Deep: set of TMapEnum;
    Effects: TEffects;
    Value: UInt;
    ManaCost: UInt;
    Rare: boolean;
  end;

const
  ItemBase: array [TItemEnum] of TItemBase = (
    /// / == All maps == ////

    // None
    (Symbol: ' '; ItemType: itNone; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 0; Color: clGray; Deep: [];
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Corpse
    (Symbol: '%'; ItemType: itCorpse; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 0; Color: clGray; Deep: [deDark_Wood .. deDrom];
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Gold
    (Symbol: '$'; ItemType: itCoin; SlotType: stNone; MaxStack: 10000;
    MaxDurability: 0; Level: 0; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 0; Color: clYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Ruby Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 25; Color: clWhite; Deep: [deDark_Wood]; Effects: [];
    Value: 10; 
    ManaCost: 0;
    Rare: False;
    ),
    // Amethyst Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 50; Color: clWhite; Deep: [deDark_Wood]; Effects: [];
    Value: 20; 
    ManaCost: 0;
    Rare: False;
    ),
    // Bismuth Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 75; Color: clWhite; Deep: [deDark_Wood]; Effects: [];
    Value: 30; 
    ManaCost: 0;
    Rare: False;
    ),
    // Silver Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clWhite; Deep: [deDark_Wood]; Effects: [];
    Value: 40; 
    ManaCost: 0;
    Rare: False;
    ),
    // Aquamarine Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 125; Color: clWhite; Deep: [deGray_Cave]; Effects: [];
    Value: 50; 
    ManaCost: 0;
    Rare: False;
    ),
    // Sapphire Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 150; Color: clWhite; Deep: [deGray_Cave]; Effects: [];
    Value: 60; 
    ManaCost: 0;
    Rare: False;
    ),
    // Quicksilver Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 175; Color: clWhite; Deep: [deGray_Cave]; Effects: [];
    Value: 70; 
    ManaCost: 0;
    Rare: False;
    ),
    // Topaz Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clWhite; Deep: [deGray_Cave]; Effects: [];
    Value: 80; 
    ManaCost: 0;
    Rare: False;
    ),
    // Sulphur Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 225; Color: clWhite; Deep: [deDeep_Cave]; Effects: [];
    Value: 90; 
    ManaCost: 0;
    Rare: False;
    ),
    // Granite Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 250; Color: clWhite; Deep: [deDeep_Cave]; Effects: [];
    Value: 100; 
    ManaCost: 0;
    Rare: False;
    ),
    // Quartz Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 275; Color: clWhite; Deep: [deDeep_Cave]; Effects: [];
    Value: 110; 
    ManaCost: 0;
    Rare: False;
    ),
    // Sacred Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clWhite; Deep: [deDeep_Cave]; Effects: [];
    Value: 120; 
    ManaCost: 0;
    Rare: False;
    ),
    // Jade Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 325; Color: clWhite; Deep: [deBlood_Cave]; Effects: [];
    Value: 130; 
    ManaCost: 0;
    Rare: False;
    ),
    // Hallowed Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 350; Color: clWhite; Deep: [deBlood_Cave]; Effects: [];
    Value: 140; 
    ManaCost: 0;
    Rare: False;
    ),
    // Coruscating Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 375; Color: clWhite; Deep: [deBlood_Cave]; Effects: [];
    Value: 150; 
    ManaCost: 0;
    Rare: False;
    ),
    // Sanctified Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 400; Color: clWhite; Deep: [deBlood_Cave]; Effects: [];
    Value: 160; 
    ManaCost: 0;
    Rare: False;
    ),
    // Divine Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 425; Color: clWhite; Deep: [deDrom]; Effects: [];
    Value: 170; 
    ManaCost: 0;
    Rare: False;
    ),
    // Gold Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 450; Color: clWhite; Deep: [deDrom]; Effects: [];
    Value: 180; 
    ManaCost: 0;
    Rare: False;
    ),
    // Diamond Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 475; Color: clWhite; Deep: [deDrom]; Effects: [];
    Value: 190; 
    ManaCost: 0;
    Rare: False;
    ),
    // Eternal Flask
    (Symbol: '!'; ItemType: itFlask; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 500; Color: clWhite; Deep: [deDrom]; Effects: [];
    Value: 200; 
    ManaCost: 0;
    Rare: False;
    ),

    // Potion of Minor Healing
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 50; Color: clLightestRed; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efLife]; Value: 50; 
    ManaCost: 0;
    Rare: False;
    ),
    // Potion of Lesser Healing
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clLightRed; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efLife]; Value: 100; 
    ManaCost: 0;
    Rare: False;
    ),
    // Potion of Greater Healing
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 150; Color: clRed; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efLife]; Value: 150; 
    ManaCost: 0;
    Rare: False;
    ),
    // Potion of Full Healing
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clDarkRed; Deep: [deBlood_Cave .. deDrom];
    Effects: [efLife]; Value: 200; 
    ManaCost: 0;
    Rare: False;
    ),

    // Potion of Minor Mana
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 40; Color: clLightestBlue; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efMana]; Value: 60; 
    ManaCost: 0;
    Rare: False;
    ),
    // Potion of Lesser Mana
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 80; Color: clLightBlue; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efMana]; Value: 120; 
    ManaCost: 0;
    Rare: False;
    ),
    // Potion of Greater Mana
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 120; Color: clBlue; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efMana]; Value: 180; 
    ManaCost: 0;
    Rare: False;
    ),
    // Potion of Full Mana
    (Symbol: '!'; ItemType: itPotion; SlotType: stNone; MaxStack: 8;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 160; Color: clDarkBlue; Deep: [deBlood_Cave .. deDrom];
    Effects: [efMana]; Value: 240; 
    ManaCost: 0;
    Rare: False;
    ),

    // Stone of Stamina
    (Symbol: '8'; ItemType: itStone; SlotType: stNone; MaxStack: 32;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 25; Color: clRed; Deep: [deDark_Wood .. deDrom]; Effects: [efLife];
    Value: 25; 
    ManaCost: 0;
    Rare: False;
    ),
    // Stone of Mana
    (Symbol: '8'; ItemType: itStone; SlotType: stNone; MaxStack: 32;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 20; Color: clBlue; Deep: [deDark_Wood .. deDrom]; Effects: [efMana];
    Value: 25; 
    ManaCost: 0;
    Rare: False;
    ),
    // Stone of Recovery
    (Symbol: '8'; ItemType: itStone; SlotType: stNone; MaxStack: 32;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 25; Color: clYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efLife, efMana]; Value: 25; 
    ManaCost: 0;
    Rare: False;
    ),

    // Scroll of Minor healing
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 40; Color: clLightestBlue; Deep: [deDark_Wood .. deDeep_Cave];
    Effects: [efLife]; Value: 50; ManaCost: 20; 
    Rare: False;
    ),
    // Scroll of Lesser Healing
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 80; Color: clLightBlue; Deep: [deGray_Cave .. deBlood_Cave];
    Effects: [efLife]; Value: 100; ManaCost: 30; 
    Rare: False;
    ),
    // Scroll of Greater Healing
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 160; Color: clBlue; Deep: [deDeep_Cave .. deDrom]; Effects: [efLife];
    Value: 200; ManaCost: 40; 
    Rare: False;
    ),
    // Scroll of Full Healing
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clDarkBlue; Deep: [deBlood_Cave .. deDrom];
    Effects: [efLife]; Value: 250; ManaCost: 50; 
    Rare: False;
    ),

    // Scroll of Hunger
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clDarkYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efFood]; Value: 350; ManaCost: 25; 
    Rare: False;
    ),

    // Scroll of Sidestepping
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clLightRed; Deep: [deDark_Wood .. deDeep_Cave];
    Effects: [efTeleportation]; Value: 3; ManaCost: 50; 
    Rare: False;
    ),
    // Scroll of Phasing
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clRed; Deep: [deGray_Cave .. deBlood_Cave];
    Effects: [efTeleportation]; Value: 6; ManaCost: 100; 
    Rare: False;
    ),
    // Scroll of Teleportation
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1250; Color: clDarkRed; Deep: [deDeep_Cave .. deDrom];
    Effects: [efTeleportation]; Value: 10; ManaCost: 150; 
    Rare: False;
    ),
    // Scroll of Disappearing
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clDarkRed; Deep: [deBlood_Cave .. deDrom];
    Effects: [efTeleportation]; Value: 15; ManaCost: 200; 
    Rare: False;
    ),

    // Scroll of Town Portal
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 75; Color: clLightGreen; Deep: [deDark_Wood .. deDrom];
    Effects: [efTownPortal]; Value: 0; ManaCost: 20; 
    Rare: False;
    ),
    // Scroll of Bloodlust
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clLightRed; Deep: [deDark_Wood .. deDrom];
    Effects: [efBloodlust]; Value: 10; ManaCost: 25; 
    Rare: False;
    ),
    // Scroll of Identify
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 35; Color: clLightYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efIdentification]; Value: 1; ManaCost: 5; 
    Rare: False;
    ),
    // Scroll of Full Identify
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 75; Color: clLightYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efAllIdentification]; Value: 1; ManaCost: 15; 
    Rare: False;
    ),
    // Scroll of Enchant Item
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clLightBlue; Deep: [deDark_Wood .. deDrom];
    Effects: [efEnchantItem]; Value: 1; ManaCost: 75; Rare: True; ),
    // Scroll of Recharge
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 500; Color: clDarkBlue; Deep: [deDark_Wood .. deDrom];
    Effects: [efRechargeWand]; Value: 0; ManaCost: 50;
    Rare: False;
    ),
    // Scroll of Arcane
    (Symbol: '?'; ItemType: itScroll; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 400; Color: clLightestBlue; Deep: [deDark_Wood .. deDrom];
    Effects: [efDisenchant]; Value: 0; ManaCost: 30; 
    Rare: False;
    ),

    // Rune of minor healing
    (Symbol: '*'; ItemType: itRune; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clLightestRed; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efLife]; Value: 75; ManaCost: 20; Rare: True; ),
    // Rune of lesser healing
    (Symbol: '*'; ItemType: itRune; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clLightRed; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efLife]; Value: 150; ManaCost: 30; Rare: True; ),
    // Rune of greater healing
    (Symbol: '*'; ItemType: itRune; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clRed; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efLife]; Value: 250; ManaCost: 40; Rare: True; ),
    // Rune of full healing
    (Symbol: '*'; ItemType: itRune; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clDarkRed; Deep: [deBlood_Cave .. deDrom];
    Effects: [efLife]; Value: 250; ManaCost: 50; Rare: True; ),

    // Rune of teleportation
    (Symbol: '*'; ItemType: itRune; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 7000; Color: clDarkRed; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efTeleportation]; Value: 10; ManaCost: 150; Rare: True; ),
    // Rune of town portal
    (Symbol: '*'; ItemType: itRune; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 4800; Color: clLightGreen; Deep: [deDark_Wood .. deDrom];
    Effects: [efTownPortal]; Value: 0; ManaCost: 50; Rare: True; ),

    // Bread ration
    (Symbol: ':'; ItemType: itFood; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efFood]; Value: 600; 
    ManaCost: 0;
    Rare: False;
    ),
    // Valley root
    (Symbol: ':'; ItemType: itPlant; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clLightestYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efFood]; Value: 300; 
    ManaCost: 0;
    Rare: False;
    ),
    // Rat pod
    (Symbol: ':'; ItemType: itPlant; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 150; Color: clLightestGreen; Deep: [deDark_Wood .. deDrom];
    Effects: [efFood]; Value: 450; 
    ManaCost: 0;
    Rare: False;
    ),
    // Kobold bulb
    (Symbol: ':'; ItemType: itPlant; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 50; Color: clLightestGreen; Deep: [deDark_Wood .. deDrom];
    Effects: [efFood]; Value: 150; 
    ManaCost: 0;
    Rare: False;
    ),
    // Hunk of Meat
    (Symbol: ':'; ItemType: itFood; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clLightestYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efFood]; Value: 900; 
    ManaCost: 0;
    Rare: False;
    ),

    // Key
    (Symbol: '`'; ItemType: itKey; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 50; Color: clYellow; Deep: [deDark_Wood .. deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Torch
    (Symbol: 'i'; ItemType: itTorch; SlotType: stTorch; MaxStack: 1;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 60; Color: clLighterRed; Deep: [deDark_Wood .. deDrom]; Effects: [];
    Value: 100; 
    ManaCost: 0;
    Rare: False;
    ),
    // Oil Lamp
    (Symbol: 'O'; ItemType: itTorch; SlotType: stTorch; MaxStack: 1;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 90; Color: clLighterYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [];
    Value: 150; 
    ManaCost: 0;
    Rare: False;
    ),

    // Light Orb
    (Symbol: 'o'; ItemType: itOrb; SlotType: stNone; MaxStack: 10;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 75; Color: clLightYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efLight]; Value: 150; 
    ManaCost: 0;
    Rare: False;
    ),
    // Life Orb
    (Symbol: 'o'; ItemType: itOrb; SlotType: stNone; MaxStack: 10;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 55; Color: clLightRed; Deep: [deDark_Wood .. deDrom];
    Effects: [efLife, efCurePoison]; Value: 45; 
    ManaCost: 0;
    Rare: False;
    ),
    // Mana Orb
    (Symbol: 'o'; ItemType: itOrb; SlotType: stNone; MaxStack: 10;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 25; Color: clLightBlue; Deep: [deDark_Wood .. deDrom];
    Effects: [efMana]; Value: 35; 
    ManaCost: 0;
    Rare: False;
    ),
    // Arcane Orb
    (Symbol: 'o'; ItemType: itOrb; SlotType: stNone; MaxStack: 10;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 65; Color: clLightGreen; Deep: [deDark_Wood .. deDrom];
    Effects: [efCharges]; Value: 10;
    ManaCost: 0;
    Rare: False;
    ),

    // Healing Herb
    (Symbol: ':'; ItemType: itPlant; SlotType: stNone; MaxStack: 16;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 15; Color: clYellow; Deep: [deDark_Wood .. deDrom];
    Effects: [efLife, efFood]; Value: 25; 
    ManaCost: 0;
    Rare: False;
    ),

    // Ruby #1
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clRed; Deep: [deDark_Wood]; Effects: [efCraftStr];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ruby #2
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clRed; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efCraftStr]; Value: 1;
    ManaCost: 0;
    Rare: False;
    ),
    // Ruby #3
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1250; Color: clRed; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efCraftStr]; Value: 2; ManaCost: 0;
    Rare: True; ),
    // Ruby #4
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clRed; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efCraftStr]; Value: 3; ManaCost: 0;
    Rare: True; ),
    // Ruby #5
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1750; Color: clRed; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftStr]; Value: 4; ManaCost: 0;
    Rare: True; ),
    // Ruby #6
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clRed; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftStr]; Value: 5; ManaCost: 0;
    Rare: True; ),
    // Ruby #7
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clRed; Deep: [deDrom]; Effects: [efCraftStr]; Value: 6;
    ManaCost: 0;
    Rare: True; ),

    // Topaz #1
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clYellow; Deep: [deDark_Wood]; Effects: [efCraftDex];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Topaz #2
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clYellow; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efCraftDex]; Value: 1;
    ManaCost: 0;
    Rare: False;
    ),
    // Topaz #3
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1250; Color: clYellow; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efCraftDex]; Value: 2; ManaCost: 0;
    Rare: True; ),
    // Topaz #4
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clYellow; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efCraftDex]; Value: 3; ManaCost: 0;
    Rare: True; ),
    // Topaz #5
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1750; Color: clYellow; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftDex]; Value: 4; ManaCost: 0;
    Rare: True; ),
    // Topaz #6
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clYellow; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftDex]; Value: 5; ManaCost: 0;
    Rare: True; ),
    // Topaz #7
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clYellow; Deep: [deDrom]; Effects: [efCraftDex];
    Value: 6; ManaCost: 0;
    Rare: True; ),

    // Sapphire #1
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clBlue; Deep: [deDark_Wood]; Effects: [efCraftWil];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Sapphire #2
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clBlue; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efCraftWil]; Value: 1;
    ManaCost: 0;
    Rare: False;
    ),
    // Sapphire #3
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1250; Color: clBlue; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efCraftWil]; Value: 2; ManaCost: 0;
    Rare: True; ),
    // Sapphire #4
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clBlue; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efCraftWil]; Value: 3; ManaCost: 0;
    Rare: True; ),
    // Sapphire #5
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1750; Color: clBlue; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftWil]; Value: 4; ManaCost: 0;
    Rare: True; ),
    // Sapphire #6
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clBlue; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftWil]; Value: 5; ManaCost: 0;
    Rare: True; ),
    // Sapphire #7
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clBlue; Deep: [deDrom]; Effects: [efCraftWil]; Value: 6;
    ManaCost: 0;
    Rare: True; ),

    // Emerald #1
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clGreen; Deep: [deDark_Wood]; Effects: [efCraftPer];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Emerald #2
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clGreen; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efCraftPer]; Value: 1;
    ManaCost: 0;
    Rare: False;
    ),
    // Emerald #3
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1250; Color: clGreen; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efCraftPer]; Value: 2; ManaCost: 0;
    Rare: True; ),
    // Emerald #4
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clGreen; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efCraftPer]; Value: 3; ManaCost: 0;
    Rare: True; ),
    // Emerald #5
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1750; Color: clGreen; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftPer]; Value: 4; ManaCost: 0;
    Rare: True; ),
    // Emerald #6
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clGreen; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftPer]; Value: 5; ManaCost: 0;
    Rare: True; ),
    // Emerald #7
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clGreen; Deep: [deDrom]; Effects: [efCraftPer];
    Value: 6; ManaCost: 0;
    Rare: True; ),

    // Diamond #1
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clWhite; Deep: [deDark_Wood]; Effects: [efCraftAtr];
    Value: 0; ManaCost: 0;
    Rare: True; ),
    // Diamond #2
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clWhite; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efCraftAtr]; Value: 1; ManaCost: 0;
    Rare: True; ),
    // Diamond #3
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clWhite; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [efCraftAtr]; Value: 2; ManaCost: 0;
    Rare: True; ),
    // Diamond #4
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clWhite; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efCraftAtr]; Value: 3; ManaCost: 0;
    Rare: True; ),
    // Diamond #5
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 3000; Color: clWhite; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftAtr]; Value: 4; ManaCost: 0;
    Rare: True; ),
    // Diamond #6
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 3500; Color: clWhite; Deep: [deBlood_Cave .. deDrom];
    Effects: [efCraftAtr]; Value: 5; ManaCost: 0;
    Rare: True; ),
    // Diamond #7
    (Symbol: '$'; ItemType: itGem; SlotType: stNone; MaxStack: 3;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 4000; Color: clWhite; Deep: [deDrom]; Effects: [efCraftAtr];
    Value: 0;
    ManaCost: 0;
    Rare: True; ),

    // Ring #1
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 15; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clYellow; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #2
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 20; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1250; Color: clYellow; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #3
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 25; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clYellow; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #4
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 30; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1750; Color: clYellow; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #5
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 35; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clYellow; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #6
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 40; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1250; Color: clYellow; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #7
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 45; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clYellow; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #8
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 50; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1750; Color: clYellow; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #9
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 55; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clYellow; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring #10
    (Symbol: '='; ItemType: itRing; SlotType: stFinger; MaxStack: 1;
    MaxDurability: 60; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clYellow; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Amulet #1
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 35; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1200; Color: clYellow; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #2
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 45; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1400; Color: clYellow; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #3
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 55; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1600; Color: clYellow; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #4
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 65; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1800; Color: clYellow; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #5
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 75; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2000; Color: clYellow; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #6
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 85; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2200; Color: clYellow; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #7
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 95; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2400; Color: clYellow; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #8
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 105; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2600; Color: clYellow; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #9
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 115; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2800; Color: clYellow; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Amulet #10
    (Symbol: ''''; ItemType: itAmulet; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 125; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 3000; Color: clYellow; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Talisman #1
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 40; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clYellow; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #2
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 50; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1300; Color: clYellow; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #3
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 60; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1600; Color: clYellow; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #4
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 70; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1900; Color: clYellow; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #5
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 80; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2200; Color: clYellow; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #6
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 90; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clYellow; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #7
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 100; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2800; Color: clYellow; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #8
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 110; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 3100; Color: clYellow; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #9
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 120; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 3500; Color: clYellow; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Talisman #10
    (Symbol: ''''; ItemType: itTalisman; SlotType: stNeck; MaxStack: 1;
    MaxDurability: 130; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 4000; Color: clYellow; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Yew Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 10; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 1; Max: 2; ); MaxDamage: (Min: 3; Max: 4; ));
    Price: 550; Color: clDarkBlue; Deep: [deDark_Wood]; Effects: [];
    Value: 100;
    ManaCost: 0;
    Rare: False;
    ),
    // Water Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 12; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 5; Max: 6; ); MaxDamage: (Min: 7; Max: 8; ));
    Price: 600; Color: clDarkBlue; Deep: [deDark_Wood]; Effects: [];
    Value: 120;
    ManaCost: 0;
    Rare: False;
    ),
    // Bone Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 14; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 9; Max: 10; ); MaxDamage: (Min: 11; Max: 12; ));
    Price: 650; Color: clDarkBlue; Deep: [deGray_Cave]; Effects: [];
    Value: 140;
    ManaCost: 0;
    Rare: False;
    ),
    // Ivory Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 16; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 13; Max: 14; ); MaxDamage: (Min: 15; Max: 16; ));
    Price: 700; Color: clDarkBlue; Deep: [deGray_Cave]; Effects: [];
    Value: 160;
    ManaCost: 0;
    Rare: False;
    ),
    // Grim Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 18; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 17; Max: 18; ); MaxDamage: (Min: 19; Max: 20; ));
    Price: 750; Color: clDarkBlue; Deep: [deDeep_Cave]; Effects: [];
    Value: 180;
    ManaCost: 0;
    Rare: False;
    ),
    // Obsidian Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 20; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 21; Max: 22; ); MaxDamage: (Min: 23; Max: 24; ));
    Price: 800; Color: clDarkBlue; Deep: [deDeep_Cave]; Effects: [];
    Value: 200;
    ManaCost: 0;
    Rare: False;
    ),
    // Grave Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 22; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 25; Max: 26; ); MaxDamage: (Min: 27; Max: 28; ));
    Price: 850; Color: clDarkBlue; Deep: [deBlood_Cave]; Effects: [];
    Value: 220;
    ManaCost: 0;
    Rare: False;
    ),
    // Mystic Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 24; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 29; Max: 30; ); MaxDamage: (Min: 31; Max: 32; ));
    Price: 900; Color: clDarkBlue; Deep: [deBlood_Cave]; Effects: [];
    Value: 240;
    ManaCost: 0;
    Rare: False;
    ),
    // Lich Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 27; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 33; Max: 34; ); MaxDamage: (Min: 35; Max: 36; ));
    Price: 950; Color: clLightRed; Deep: [deDrom]; Effects: [];
    Value: 250;
    ManaCost: 0;
    Rare: False;
    ),
    // Celestial Wand
    (Symbol: '-'; ItemType: itWand; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 30; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 37; Max: 38; ); MaxDamage: (Min: 39; Max: 40; ));
    Price: 1000; Color: clDarkGreen; Deep: [deDrom]; Effects: [];
    Value: 300; ManaCost: 0;
    Rare: True),

    // Quarterstaff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 12; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 1; Max: 2; ); MaxDamage: (Min: 2; Max: 3; ));
    Price: 300; Color: clDarkGreen; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Long Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 15; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 2; Max: 3; ); MaxDamage: (Min: 4; Max: 5; ));
    Price: 400; Color: clDarkYellow; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Wonder Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 18; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 3; Max: 4; ); MaxDamage: (Min: 4; Max: 5; ));
    Price: 500; Color: clYellow; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Cedar Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 21; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 4; Max: 5; ); MaxDamage: (Min: 6; Max: 7; ));
    Price: 600; Color: clGreen; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Battle Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 24; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 5; Max: 6; ); MaxDamage: (Min: 6; Max: 7; ));
    Price: 700; Color: clLightGray; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 27; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 6; Max: 7; ); MaxDamage: (Min: 8; Max: 9; ));
    Price: 800; Color: clDarkBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Judgment Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 30; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 7; Max: 8; ); MaxDamage: (Min: 8; Max: 9; ));
    Price: 900; Color: clLightBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Elven Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 33; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 8; Max: 9; ); MaxDamage: (Min: 10; Max: 11; ));
    Price: 1000; Color: clLightGreen; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Wizard Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 36; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 9; Max: 10; ); MaxDamage: (Min: 11; Max: 12; ));
    Price: 1100; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Rune Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 40; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 11; Max: 12; ); MaxDamage: (Min: 13; Max: 14; ));
    Price: 1200; Color: clDarkGreen; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Gothic Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 50; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 12; Max: 14; ); MaxDamage: (Min: 15; Max: 18; ));
    Price: 1350; Color: clLightRed; Deep: [deDrom]; Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: True),
    // Archon Staff
    (Symbol: '|'; ItemType: itStaff; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 60; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 13; Max: 15; ); MaxDamage: (Min: 16; Max: 20; ));
    Price: 1500; Color: clDarkYellow; Deep: [deDrom]; Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: True),


    // Small_Dagger
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 13; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 1; Max: 1; ); MaxDamage: (Min: 2; Max: 3; ));
    Price: 100; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Short_Dagger
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 13; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 1; Max: 2; ); MaxDamage: (Min: 3; Max: 4; ));
    Price: 125; Color: clLighterBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Dagger
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 16; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 5; Max: 6; ); MaxDamage: (Min: 7; Max: 8; ));
    Price: 150; Color: clDarkBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Kris
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 19; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 11; Max: 12; ); MaxDamage: (Min: 13; Max: 14; ));
    Price: 175; Color: clDarkBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Dirk
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 22; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 15; Max: 16; ); MaxDamage: (Min: 17; Max: 18; ));
    Price: 200; Color: clDarkBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Rondel
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 25; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 21; Max: 22; ); MaxDamage: (Min: 23; Max: 24; ));
    Price: 225; Color: clDarkBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Poignard
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 28; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 25; Max: 26; ); MaxDamage: (Min: 27; Max: 28; ));
    Price: 250; Color: clDarkBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Katar
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 31; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 31; Max: 32; ); MaxDamage: (Min: 33; Max: 34; ));
    Price: 275; Color: clDarkBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Blood_Spike
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 34; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 35; Max: 36; ); MaxDamage: (Min: 37; Max: 38; ));
    Price: 300; Color: clDarkBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Mithril_Blade
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 37; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 41; Max: 42; ); MaxDamage: (Min: 43; Max: 44; ));
    Price: 325; Color: clDarkBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Divine_Stiletto
    (Symbol: '-'; ItemType: itDagger; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 40; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 45; Max: 46; ); MaxDamage: (Min: 47; Max: 48; ));
    Price: 350; Color: clDarkBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Short Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 35; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 1; Max: 2; ); MaxDamage: (Min: 3; Max: 4; ));
    Price: 200; Color: clDarkBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Hunting Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 40; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 5; Max: 6; ); MaxDamage: (Min: 7; Max: 8; ));
    Price: 250; Color: clDarkBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Long Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 45; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 11; Max: 12; ); MaxDamage: (Min: 13; Max: 14; ));
    Price: 300; Color: clDarkBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Nomad Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 50; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 15; Max: 16; ); MaxDamage: (Min: 17; Max: 18; ));
    Price: 350; Color: clDarkBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Heavy Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 55; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 21; Max: 22; ); MaxDamage: (Min: 23; Max: 24; ));
    Price: 400; Color: clDarkBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Composite Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 60; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 25; Max: 26; ); MaxDamage: (Min: 27; Max: 28; ));
    Price: 450; Color: clDarkBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Master Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 65; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 31; Max: 32; ); MaxDamage: (Min: 33; Max: 34; ));
    Price: 500; Color: clDarkBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 70; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 35; Max: 36; ); MaxDamage: (Min: 37; Max: 38; ));
    Price: 550; Color: clDarkBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Dragon Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 75; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 41; Max: 42; ); MaxDamage: (Min: 43; Max: 44; ));
    Price: 600; Color: clDarkBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ancient Bow
    (Symbol: ')'; ItemType: itBow; SlotType: stRanged; MaxStack: 1;
    MaxDurability: 80; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 45; Max: 46; ); MaxDamage: (Min: 47; Max: 48; ));
    Price: 700; Color: clDarkBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Light Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 35; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 1; Max: 1; ));
    Price: 50; Color: clDarkYellow; Deep: [deDark_Wood]; Effects: [];
    Value: 100; 
    ManaCost: 0;
    Rare: False;
    ),

    // Leather Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 50; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 1; Max: 2; ));
    Price: 60; Color: clDarkYellow; Deep: [deDark_Wood]; Effects: [];
    Value: 150; 
    ManaCost: 0;
    Rare: False;
    ),
    // Harpy Hide Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 55; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 1; Max: 3; ));
    Price: 70; Color: clDarkYellow; Deep: [deDark_Wood]; Effects: [];
    Value: 200; 
    ManaCost: 0;
    Rare: False;
    ),
    // Silverleaf Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 60; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 2; Max: 3; ));
    Price: 80; Color: clDarkYellow; Deep: [deDark_Wood]; Effects: [];
    Value: 200; 
    ManaCost: 0;
    Rare: False;
    ),
    // Troll Hide Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 65; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 2; Max: 3; ));
    Price: 90; Color: clDarkYellow; Deep: [deGray_Cave]; Effects: [];
    Value: 200; 
    ManaCost: 0;
    Rare: False;
    ),
    // Knothide_Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 70; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 2; Max: 4; ));
    Price: 100; Color: clDarkYellow; Deep: [deGray_Cave]; Effects: [];
    Value: 250; 
    ManaCost: 0;
    Rare: False;
    ),
    // Medium Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 75; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 3; Max: 4; ));
    Price: 120; Color: clDarkYellow; Deep: [deGray_Cave]; Effects: [];
    Value: 250; 
    ManaCost: 0;
    Rare: False;
    ),
    // Hunting_Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 80; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 3; Max: 4; ));
    Price: 150; Color: clDarkYellow; Deep: [deDeep_Cave]; Effects: [];
    Value: 350; 
    ManaCost: 0;
    Rare: False;
    ),
    // War Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 85; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 4; Max: 5; ));
    Price: 180; Color: clDarkYellow; Deep: [deBlood_Cave]; Effects: [];
    Value: 400; 
    ManaCost: 0;
    Rare: False;
    ),
    // Runed Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 95; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 5; Max: 7; ));
    Price: 350; Color: clYellow; Deep: [deBlood_Cave]; Effects: [];
    Value: 400;
    ManaCost: 0;
    Rare: True),
    // Quickdraw_Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 90; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 4; Max: 6; ));
    Price: 220; Color: clDarkYellow; Deep: [deBlood_Cave]; Effects: [];
    Value: 400; 
    ManaCost: 0;
    Rare: False;
    ),
    // Raptor Hide_Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 95; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 5; Max: 6; ));
    Price: 260; Color: clDarkYellow; Deep: [deDrom]; Effects: [];
    Value: 450; 
    ManaCost: 0;
    Rare: False;
    ),
    // Heavy_Quiver
    (Symbol: '/'; ItemType: itQuiver; SlotType: stQuiver; MaxStack: 1;
    MaxDurability: 100; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 6; Max: 7; ));
    Price: 300; Color: clDarkYellow; Deep: [deDrom]; Effects: [];
    Value: 500; 
    ManaCost: 0;
    Rare: False;
    ),

    // Rusty Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 30; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 3; Max: 5; ); MaxDamage: (Min: 6; Max: 9; ));
    Price: 185; Color: clDarkRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Short Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 35; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 5; Max: 7; ); MaxDamage: (Min: 10; Max: 12; ));
    Price: 210; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Broad Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 40; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 11; Max: 14; ); MaxDamage: (Min: 19; Max: 21; ));
    Price: 345; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Long Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 45; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 14; Max: 18; ); MaxDamage: (Min: 23; Max: 26; ));
    Price: 385; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Elven Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 55; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 15; Max: 20; ); MaxDamage: (Min: 25; Max: 30; ));
    Price: 520; Color: clLighterGreen; Deep: [deGray_Cave .. deDeep_Cave];
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: True;),
    // Moon Blade
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 50; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 17; Max: 20; ); MaxDamage: (Min: 27; Max: 31; ));
    Price: 570; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Scimitar
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 55; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 21; Max: 25; ); MaxDamage: (Min: 35; Max: 38; ));
    Price: 600; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Bastard Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 60; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 24; Max: 27; ); MaxDamage: (Min: 39; Max: 43; ));
    Price: 770; Color: clDarkRed; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Great Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 65; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 27; Max: 30; ); MaxDamage: (Min: 44; Max: 48; ));
    Price: 820; Color: clDarkRed; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Rune Sword
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 70; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 30; Max: 33; ); MaxDamage: (Min: 50; Max: 54; ));
    Price: 930; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Troll Slayer,
    (Symbol: '/'; ItemType: itBlade; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 75; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 33; Max: 37; ); MaxDamage: (Min: 55; Max: 60; ));
    Price: 990; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    /// / == Dark _Wood == ////

    // Cap
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 15; Level: 1; Defense: (Min: 1; Max: 2);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Cap
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 20; Level: 2; Defense: (Min: 3; Max: 4);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 150; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Hood
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 10; Level: 1; Defense: (Min: 1; Max: 2);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clLightestBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Red Hat
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 12; Level: 2; Defense: (Min: 2; Max: 3);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clLightRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Quilted Armor
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 25; Level: 1; Defense: (Min: 3; Max: 6);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Leather Armor
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 50; Level: 2; Defense: (Min: 8; Max: 11);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 500; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Light Clothes
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 20; Level: 1; Defense: (Min: 1; Max: 2);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 600; Color: clLightestBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Leather Apron
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 40; Level: 2; Defense: (Min: 3; Max: 4);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 800; Color: clLightestBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Leather Gloves
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 10; Level: 1; Defense: (Min: 1; Max: 2);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Hide Gloves
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 15; Level: 2; Defense: (Min: 3; Max: 4);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 150; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Shoes
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 15; Level: 1; Defense: (Min: 1; Max: 3);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Leather Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 20; Level: 2; Defense: (Min: 4; Max: 6);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 250; Color: clWhite; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Buckler
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 25; Level: 1; Defense: (Min: 3; Max: 6);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 120; Color: clLightBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Targe Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 30; Level: 2; Defense: (Min: 7; Max: 10);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clLightBlue; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Hatchet
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 30; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 3; Max: 5; ); MaxDamage: (Min: 6; Max: 8; ));
    Price: 165; Color: clDarkRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Battle Axe
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 35; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 7; Max: 9; ); MaxDamage: (Min: 11; Max: 12; ));
    Price: 195; Color: clDarkRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Short Spear
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 30; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 1; Max: 3; ); MaxDamage: (Min: 4; Max: 5; ));
    Price: 150; Color: clDarkRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Spear
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 35; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 2; Max: 4; ); MaxDamage: (Min: 5; Max: 7; ));
    Price: 180; Color: clDarkRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Slag Hammer
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 30; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 2; Max: 4; ); MaxDamage: (Min: 5; Max: 6; ));
    Price: 175; Color: clDarkRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Spiked Cudgel
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 35; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 3; Max: 5; ); MaxDamage: (Min: 7; Max: 9; ));
    Price: 220; Color: clDarkRed; Deep: [deDark_Wood]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    /// / == Gray Cave == ////

    // Helm
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 25; Level: 3; Defense: (Min: 4; Max: 6);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Grand Helm
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 30; Level: 4; Defense: (Min: 6; Max: 8);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 400; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Leather Cap
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 15; Level: 3; Defense: (Min: 2; Max: 3);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 600; Color: clLightestBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Mask
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 18; Level: 4; Defense: (Min: 3; Max: 4);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 700; Color: clLightestBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // HardLeather Armor
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 75; Level: 3; Defense: (Min: 12; Max: 15);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 700; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Battle Armor
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 100; Level: 4; Defense: (Min: 17; Max: 20);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 900; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Fancy Clothes
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 60; Level: 3; Defense: (Min: 5; Max: 6);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clLightestBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Robe
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 75; Level: 4; Defense: (Min: 7; Max: 8);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1300; Color: clLightestBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Kobold Gloves
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 22; Level: 3; Defense: (Min: 5; Max: 6);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Chain Gloves
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 29; Level: 4; Defense: (Min: 7; Max: 8);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 250; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Mesh Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 30; Level: 3; Defense: (Min: 7; Max: 9);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Heavy Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 40; Level: 4; Defense: (Min: 10; Max: 12);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 400; Color: clWhite; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Small Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 35; Level: 3; Defense: (Min: 10; Max: 12);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 275; Color: clLightBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Kite Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 40; Level: 4; Defense: (Min: 13; Max: 15);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 380; Color: clLightBlue; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Meat Axe
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 40; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 12; Max: 14; ); MaxDamage: (Min: 16; Max: 19; ));
    Price: 330; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Flesh Tearer
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 45; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 16; Max: 18; ); MaxDamage: (Min: 21; Max: 24; ));
    Price: 355; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Javelin
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 40; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 4; Max: 6; ); MaxDamage: (Min: 10; Max: 12; ));
    Price: 320; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Fuscina
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 45; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 5; Max: 7; ); MaxDamage: (Min: 16; Max: 19; ));
    Price: 360; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Warhammer
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 40; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 6; Max: 9; ); MaxDamage: (Min: 11; Max: 13; ));
    Price: 345; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Mace
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 45; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 8; Max: 10; ); MaxDamage: (Min: 17; Max: 19; ));
    Price: 410; Color: clDarkRed; Deep: [deGray_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    /// / == Deep Cave == ////

    // Great Helm
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 35; Level: 5; Defense: (Min: 8; Max: 10);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 500; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Full Helm
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 40; Level: 6; Defense: (Min: 10; Max: 12);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Bone Helmet
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 20; Level: 5; Defense: (Min: 4; Max: 5);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clLightestBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Wizard Hat
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 25; Level: 6; Defense: (Min: 5; Max: 6);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1200; Color: clLightestBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Brigantine Armor
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 125; Level: 5; Defense: (Min: 21; Max: 25);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Ring Mail
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 150; Level: 6; Defense: (Min: 26; Max: 30);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1200; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Light Furs
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 85; Level: 5; Defense: (Min: 9; Max: 10);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clLightestBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Clean Robe
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 100; Level: 6; Defense: (Min: 11; Max: 12);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1700; Color: clLightestBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Etched Gloves
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 35; Level: 5; Defense: (Min: 9; Max: 10);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Heavy Gloves
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 40; Level: 6; Defense: (Min: 11; Max: 12);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 350; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Greaves
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 50; Level: 5; Defense: (Min: 13; Max: 15);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 500; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Boneweave Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 60; Level: 6; Defense: (Min: 16; Max: 18);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 650; Color: clWhite; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Bone Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 45; Level: 5; Defense: (Min: 16; Max: 18);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 450; Color: clLightBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Heater Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 50; Level: 6; Defense: (Min: 19; Max: 21);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 590; Color: clLightBlue; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // War Axe
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 50; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 21; Max: 24; ); MaxDamage: (Min: 26; Max: 30; ));
    Price: 560; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Dark Axe
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 55; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 24; Max: 27; ); MaxDamage: (Min: 30; Max: 33; ));
    Price: 585; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Spear
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 50; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 6; Max: 10; ); MaxDamage: (Min: 25; Max: 28; ));
    Price: 540; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Harpoon
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 55; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 7; Max: 11; ); MaxDamage: (Min: 35; Max: 39; ));
    Price: 575; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Flanged Mace
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 50; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 11; Max: 14; ); MaxDamage: (Min: 22; Max: 25; ));
    Price: 590; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Gavel
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 55; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 15; Max: 18; ); MaxDamage: (Min: 30; Max: 33; ));
    Price: 650; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    /// / == Blood Cave == ////

    // Horned Helmet
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 45; Level: 7; Defense: (Min: 12; Max: 14);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 850; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Spired Helm
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 50; Level: 8; Defense: (Min: 14; Max: 16);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Diadem
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 30; Level: 7; Defense: (Min: 6; Max: 7);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1300; Color: clLightestBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Tiara
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 35; Level: 8; Defense: (Min: 7; Max: 8);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1700; Color: clLightestBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Chain Mail
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 175; Level: 7; Defense: (Min: 31; Max: 35);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1300; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Scale Mail
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 200; Level: 8; Defense: (Min: 36; Max: 40);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1600; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Thick Furs
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 120; Level: 7; Defense: (Min: 13; Max: 14);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1900; Color: clLightestBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Hard Robe
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 150; Level: 8; Defense: (Min: 15; Max: 16);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2100; Color: clLightestBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Battle Gauntlets
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 45; Level: 7; Defense: (Min: 13; Max: 14);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 400; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Gauntlets
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 50; Level: 8; Defense: (Min: 15; Max: 16);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 450; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Chain Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 70; Level: 7; Defense: (Min: 19; Max: 21);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 700; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 80; Level: 8; Defense: (Min: 22; Max: 24);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 850; Color: clWhite; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Heavy Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 60; Level: 7; Defense: (Min: 22; Max: 24);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 740; Color: clLightBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Large Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 75; Level: 8; Defense: (Min: 25; Max: 27);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 860; Color: clLightBlue; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Berserker Axe
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 60; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 28; Max: 32; ); MaxDamage: (Min: 36; Max: 38; ));
    Price: 750; Color: clDarkRed; Deep: [deDeep_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Marauder Axe
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 65; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 32; Max: 35; ); MaxDamage: (Min: 41; Max: 45; ));
    Price: 885; Color: clDarkRed; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Silvan Whisper
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 60; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 8; Max: 11; ); MaxDamage: (Min: 50; Max: 52; ));
    Price: 720; Color: clDarkRed; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Impaler
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 65; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 9; Max: 11; ); MaxDamage: (Min: 65; Max: 67; ));
    Price: 790; Color: clDarkRed; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Barbarous Mace
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 60; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 19; Max: 22; ); MaxDamage: (Min: 38; Max: 41; ));
    Price: 780; Color: clDarkRed; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Adept Hammer
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 65; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 24; Max: 27; ); MaxDamage: (Min: 48; Max: 51; ));
    Price: 850; Color: clDarkRed; Deep: [deBlood_Cave]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    /// / == Drom == ////

    // Casque
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 60; Level: 9; Defense: (Min: 16; Max: 18);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1300; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Winged Helm
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 75; Level: 10; Defense: (Min: 18; Max: 20);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1500; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Magic Helmet
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 40; Level: 9; Defense: (Min: 8; Max: 10);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2300; Color: clLightestBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Crown
    (Symbol: '^'; ItemType: itHeadgear; SlotType: stHead; MaxStack: 1;
    MaxDurability: 50; Level: 10; Defense: (Min: 10; Max: 12);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2800; Color: clLightestBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Splint Mail
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 225; Level: 9; Defense: (Min: 41; Max: 45);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1900; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Plate Mail
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 250; Level: 10; Defense: (Min: 46; Max: 50);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2500; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Moloch Robe
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 180; Level: 9; Defense: (Min: 17; Max: 18);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 2600; Color: clLightestBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Boneweave Hauberk
    (Symbol: '&'; ItemType: itBodyArmor; SlotType: stTorso; MaxStack: 1;
    MaxDurability: 200; Level: 10; Defense: (Min: 19; Max: 20);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 3000; Color: clLightestBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Troll Gauntlets
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 55; Level: 9; Defense: (Min: 17; Max: 18);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 500; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Plated Gauntlets
    (Symbol: '%'; ItemType: itHands; SlotType: stHands; MaxStack: 1;
    MaxDurability: 60; Level: 10; Defense: (Min: 19; Max: 20);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 600; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Battle Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 90; Level: 9; Defense: (Min: 25; Max: 27);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 900; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Plate Boots
    (Symbol: ';'; ItemType: itFeet; SlotType: stFeet; MaxStack: 1;
    MaxDurability: 100; Level: 10; Defense: (Min: 28; Max: 30);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clWhite; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Tower Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 100; Level: 9; Defense: (Min: 28; Max: 30);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 920; Color: clLightBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Gothic Shield
    (Symbol: '+'; ItemType: itShield; SlotType: stOffHand; MaxStack: 1;
    MaxDurability: 150; Level: 10; Defense: (Min: 31; Max: 35);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1000; Color: clLightBlue; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Chopper
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 70; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 36; Max: 39; ); MaxDamage: (Min: 45; Max: 49; ));
    Price: 940; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Demon Axe,
    (Symbol: '('; ItemType: itAxe; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 75; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 40; Max: 45; ); MaxDamage: (Min: 50; Max: 55; ));
    Price: 980; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Soul Reaver
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 70; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 10; Max: 12; ); MaxDamage: (Min: 80; Max: 89; ));
    Price: 940; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Honed Spear,
    (Symbol: '|'; ItemType: itSpear; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 75; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 10; Max: 15; ); MaxDamage: (Min: 90; Max: 100; ));
    Price: 970; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // War Maul
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 70; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 30; Max: 35; ); MaxDamage: (Min: 65; Max: 69; ));
    Price: 950; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Doom Hammer
    (Symbol: ')'; ItemType: itMace; SlotType: stMainHand; MaxStack: 1;
    MaxDurability: 75; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 36; Max: 40; ); MaxDamage: (Min: 70; Max: 80; ));
    Price: 1000; Color: clDarkRed; Deep: [deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Arrows
    (Symbol: '{'; ItemType: itArrow; SlotType: stNone; MaxStack: 999;
    MaxDurability: 0; Level: 0; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1; Color: clDarkYellow; Deep: [deDark_Wood .. deDrom]; 
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),

    // Spellbook
    (Symbol: '?'; ItemType: itSpellbook; SlotType: stSpellbook; MaxStack: 1;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clWhite; Deep: [deDark_Wood .. deDrom];
    Effects: []; Value: 0; ManaCost: 0; 
    Rare: False;
    ),

    // Magic Books
    // Arcane Book of Mana Shield
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clLightestBlue; Deep: [deDark_Wood];
    Effects: []; Value: 1; ManaCost: 0; 
    Rare: False;
    ),
    // Divine Book of Heal
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 250; Color: clWhite; Deep: [deDark_Wood];
    Effects: []; Value: 2; ManaCost: 0; 
    Rare: False;
    ),
    // Nature Book of Regeneration
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clBlue; Deep: [deDark_Wood];
    Effects: []; Value: 3; ManaCost: 0; 
    Rare: False;
    ),
    // Shadow Book of Curse
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 150; Color: clGray; Deep: [deDark_Wood];
    Effects: []; Value: 4; ManaCost: 0; 
    Rare: False;
    ),
    // Elemental Book of Fire Arrow
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 220; Color: clLighterRed; Deep: [deDark_Wood];
    Effects: []; Value: 5; ManaCost: 0; 
    Rare: False;
    ),
    // Arcane Book of Teleport
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 400; Color: clLightBlue; Deep: [deGray_Cave];
    Effects: []; Value: 6; ManaCost: 0; 
    Rare: False;
    ),
    // Divine Book of Cure Poison
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 280; Color: clBlue; Deep: [deGray_Cave];
    Effects: []; Value: 7; ManaCost: 0; 
    Rare: False;
    ),
    // Nature Book of Verdant Spear
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 360; Color: clLightGreen; Deep: [deGray_Cave];
    Effects: []; Value: 8; ManaCost: 0; 
    Rare: False;
    ),
    // Shadow Book of Drain Life
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 380; Color: clLightestBlue; Deep: [deGray_Cave];
    Effects: []; Value: 9; ManaCost: 0; 
    Rare: False;
    ),
    // Elemental Book of Ignite
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 350; Color: clLightBlue; Deep: [deGray_Cave];
    Effects: []; Value: 10; ManaCost: 0; 
    Rare: False;
    ),
    // Arcane Book of Town Portal
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 420; Color: clLightestBlue; Deep: [deDeep_Cave];
    Effects: []; Value: 11; ManaCost: 0; 
    Rare: False;
    ),
    // Divine Book of Cure Weakness
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 480; Color: clLightBlue; Deep: [deDeep_Cave];
    Effects: []; Value: 12; ManaCost: 0; 
    Rare: False;
    ),
    // Nature Book of Nature's Eye
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 390; Color: clLightGreen; Deep: [deDeep_Cave];
    Effects: []; Value: 13; ManaCost: 0; 
    Rare: False;
    ),
    // Shadow Book of Blind
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 470; Color: clLightGray; Deep: [deDeep_Cave];
    Effects: []; Value: 14; ManaCost: 0; 
    Rare: False;
    ),
    // Elemental Book of Lightning
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 450; Color: clWhite; Deep: [deDeep_Cave];
    Effects: []; Value: 15; ManaCost: 0; 
    Rare: False;
    ),

    {
    // Arcane
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 460; Color: clLightBlue; Deep: [deBlood_Cave]; ),
    // Divine
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 550; Color: clBlue; Deep: [deBlood_Cave]; ),
    // Nature
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 650; Color: clDarkBlue; Deep: [deBlood_Cave]; ),
    // Shadow
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 570; Color: clLightestBlue; Deep: [deBlood_Cave]; ),
    // Elemental
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 600; Color: clLightBlue; Deep: [deBlood_Cave]; ),
    // Arcane
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 700; Color: clBlue; Deep: [deDrom]; ),
    // Divine
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 680; Color: clDarkBlue; Deep: [deDrom]; ),
    // Nature
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 720; Color: clLightestBlue; Deep: [deDrom]; ),
    // Shadow
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 750; Color: clLightBlue; Deep: [deDrom]; ),
    // Elemental
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 800; Color: clBlue; Deep: [deDrom]; ),
    }
    // Viper Toxin
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 40; Color: clYellow; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efPoisonWeapon]; Value: 10;
    ManaCost: 0;
    Rare: False;
    ),
    // Wyvern Venom
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 60; Color: clDarkGreen; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efPoisonWeapon]; Value: 15; 
    ManaCost: 0;
    Rare: False;
    ),
    // Blackfang Poison
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 80; Color: clGray; Deep: [deDark_Wood .. deGray_Cave];
    Effects: [efPoisonWeapon]; Value: 20; 
    ManaCost: 0;
    Rare: False;
    ),
    // Widowmaker Toxin
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 2; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 100; Color: clWhite; Deep: [deDark_Wood .. deDeep_Cave];
    Effects: [efPoisonWeapon]; Value: 25; 
    ManaCost: 0;
    Rare: False;
    ),
    // Basilisk Venom
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 3; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 120; Color: clLightGreen; Deep: [deDark_Wood .. deDeep_Cave];
    Effects: [efPoisonWeapon]; Value: 30; 
    ManaCost: 0;
    Rare: False;
    ),
    // Toxic Extract
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 4; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 140; Color: clDarkYellow; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efPoisonWeapon]; Value: 35; 
    ManaCost: 0;
    Rare: False;
    ),
    // Spider Venom
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 5; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 160; Color: clWhite; Deep: [deDeep_Cave .. deBlood_Cave];
    Effects: [efPoisonWeapon]; Value: 40; 
    ManaCost: 0;
    Rare: False;
    ),
    // Deadly Poison
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 6; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 180; Color: clLightGray; Deep: [deBlood_Cave .. deDrom];
    Effects: [efPoisonWeapon]; Value: 45; 
    ManaCost: 0;
    Rare: False;
    ),
    // Manticore Venom
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 7; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 200; Color: clRed; Deep: [deBlood_Cave .. deDrom];
    Effects: [efPoisonWeapon]; Value: 50; 
    ManaCost: 0;
    Rare: False;
    ),
    // Hydra Venom
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 8; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 220; Color: clGreen; Deep: [deDrom];
    Effects: [efPoisonWeapon]; Value: 55; 
    ManaCost: 0;
    Rare: False;
    ),
    // Void Poison
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 9; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 250; Color: clDarkBlue; Deep: [deDrom];
    Effects: [efPoisonWeapon]; Value: 60; 
    ManaCost: 0;
    Rare: False;
    ),
    // Black Ichor
    (Symbol: '!'; ItemType: itVenom; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 10; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 300; Color: clDarkGray; Deep: [deDrom];
    Effects: [efPoisonWeapon]; Value: 75; ManaCost: 0;
    Rare: True),

    // Big Tooth
    (Symbol: '~'; ItemType: itTrophy; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 5; Color: clWhite; Deep: [deDark_Wood .. deDrom];
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Venom Sac
    (Symbol: '~'; ItemType: itTrophy; SlotType: stNone; MaxStack: 20;
    MaxDurability: 0; Level: 1; Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 8; Color: clLightGreen; Deep: [deDark_Wood .. deDrom];
    Effects: [];
    Value: 0;
    ManaCost: 0;
    Rare: False;
    ),
    // Arcane Book of Infusion
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 1200; Color: clLightBlue; Deep: [deDrom];
    Effects: []; Value: Ord(spInfusion); ManaCost: 0; 
    Rare: False;
    ),
    // Arcane Book of Identify
    (Symbol: '?'; ItemType: itBook; SlotType: stNone; MaxStack: 1;
    MaxDurability: 0; Level: 0;
    Defense: (Min: 0; Max: 0);
    Damage: (MinDamage: (Min: 0; Max: 0; ); MaxDamage: (Min: 0; Max: 0; ));
    Price: 800; Color: clLightBlue; Deep: [deBlood_Cave];
    Effects: []; Value: Ord(spIdentify); ManaCost: 0; 
    Rare: False;
    )
    );

type

  { TItems }

  TItems = class(TEntity)
  private
    FItemName: array [TItemEnum] of string;
    function GetName(I: TItemEnum): string; overload;
  public
    Index: UInt;
    class function GetRequiredLevel(AItemEnum: TItemEnum): UInt; overload;
    class function GetRequiredLevel(const AItem: Item): UInt; overload;
    class procedure Make(ID: UInt; var AItem: Item);
    class procedure CalcItem(var AItem: Item);
    constructor Create;
    destructor Destroy; override;
    procedure Render(AX, AY: UInt);
    procedure Add(AZ: TMapEnum; AX: Int = -1; AY: Int = -1; AID: Int = -1;
      IsRare: boolean = False);
    function GetItemEnum(AItemID: Int): TItemEnum;
    function GetItemInfo(AItem: Item; IsManyItems: boolean = False;
      ACount: UInt = 0; IsShort: boolean = False; AIsShop: boolean = False): string;
    function RenderInvItem(const AX, AY, I: Int; AItem: Item;
      IsAdvInfo: boolean = False; IsRender: boolean = True;
      PriceType: TPriceType = ptNone): string;
    function GetSlotName(const SlotType: TSlotType): string;
    procedure AddItemToInv(Index: Int = 0; AFlag: boolean = False); overload;
    procedure AddItemToInv(AItemEnum: TItemEnum; AAmount: Int = 1;
      EqFlag: boolean = False; IdFlag: boolean = False; SufID: UInt = 0); overload;
    function GetInventory: string;
    function GetPrice(Price: Int; F: boolean = False): string;
    function GetLevel(L: UInt): string;
    function GetInfo(Sign: string; Value: UInt; Color: string;
      RareColor: string = ''; AIgnoreAvailability: boolean = False): string;
    function GetIcon(AValue: UInt; AIcon: string): string;
    procedure RenderInventory(PriceType: TPriceType = ptNone);
    procedure LootGold(const AX, AY: UInt);
    procedure LootArrows(const AX, AY: UInt);
    procedure Loot(const AX, AY: UInt; AItemEnum: TItemEnum); overload;
    procedure Loot(const AX, AY: UInt; AIsBoss: boolean); overload;
    property Name[I: TItemEnum]: string read GetName;
    function ChItem(AItem: Item): boolean;
    function Identify(var AItem: Item; IsNew: boolean = False;
      IsRare: boolean = False; Index: UInt = 0): boolean;
    function GetName(AItem: Item; IsShort: boolean = False): string; overload;
    function GetNameThe(AItem: Item): string;
    procedure AddItemToDungeon(AItem: Item);
    function AddItemInfo(V: array of string): string;
    function StrToItemEnum(const S: string): TItemEnum;
    procedure SetBonus(var AItem: Item; const BonusType: TBonusType;
      const Value: uint8);
    function GetBonus(const AItem: Item; const BonusType: TBonusType): uint8;
    procedure DelCorpses();
    procedure AddPlants;
    procedure ClearAllGroundItems;
  end;

var
  Items: TItems = nil;

implementation

uses
  Math,
  Classes,
  TypInfo,
  SysUtils,
  Trollhunter.Terminal,
  Trollhunter.UI.Log,
  Trollhunter.Item.Shop,
  Trollhunter.Talent,
  Trollhunter.Item.Affixes,
  Trollhunter.Attribute,
  Trollhunter.UI,
  Trollhunter.Item.Dungeon,
  Trollhunter.Item.Inventory,
  Trollhunter.Helpers,
  Trollhunter.Statistic,
  Trollhunter.Spell.School;

  { TItems }

class function TItems.GetRequiredLevel(AItemEnum: TItemEnum): UInt;
var
  LSpellID: Int;
begin
  if ItemBase[AItemEnum].ItemType = itBook then
  begin
    LSpellID := ItemBase[AItemEnum].Value;
    if (LSpellID <= Ord(spNone)) or (LSpellID > Ord(High(TSpellEnum))) then
      raise Exception.Create('Magic book has an invalid spell identifier.');
    Result := GetSpellData(TSpellEnum(LSpellID)).Level;
  end
  else
    Result := ItemBase[AItemEnum].Level;
end;

class function TItems.GetRequiredLevel(const AItem: Item): UInt;
begin
  if ItemBase[TItemEnum(AItem.ItemID)].ItemType = itBook then
    Result := GetRequiredLevel(TItemEnum(AItem.ItemID))
  else
    Result := AItem.Level;
end;

class procedure TItems.CalcItem(var AItem: Item);
var
  SB: TSuffixBase;
  PB: TPrefixBase;
  LSuffixPrice: UInt;
  LPrefixPrice: UInt;
  LPrefixPricePercent: integer;
  LSuffixRare: boolean;
  LBothAffixesBonus: UInt;
begin
  // Suffix
  LSuffixPrice := 0;
  LSuffixRare := False;
  if (AItem.Identify > 0) then
  begin
    SB := SuffixBase[TSuffixEnum(AItem.Identify)];
    LSuffixPrice := SB.Price;
    LSuffixRare := SB.Rare;
  end;
  // Prefix
  LPrefixPrice := 0;
  LPrefixPricePercent := 0;
  if (AItem.Prefix > 0) then
  begin
    PB := PrefixBase[TPrefixEnum(AItem.Prefix)];
    LPrefixPrice := PB.Price;
    LPrefixPricePercent := PB.PricePercent;
  end;
  // Suffix and Prefix together
  LBothAffixesBonus := 0;
  if (AItem.Identify > 0) and (AItem.Prefix > 0) then
    LBothAffixesBonus := 100 * AItem.Level;
  // Damage
  if (AItem.MinDamage > 0) and (AItem.MinDamage >= AItem.MaxDamage) then
    AItem.MinDamage := AItem.MaxDamage - 1;
  // Flask
  if (ItemBase[TItemEnum(AItem.ItemID)].ItemType in FlaskTypeItems) then
  begin
    AItem.Price := ItemBase[TItemEnum(AItem.ItemID)].Price + LSuffixPrice +
      LPrefixPrice + LBothAffixesBonus;
    if not LSuffixRare then
      AItem.Price := AItem.Price + AItem.Value;
    AItem.Price := AItem.Price + (AItem.Price * LPrefixPricePercent div 100);
    Exit;
  end;
  { // Oil
    if ItemBase[TItemEnum(AItem.ItemID)].ItemType in OilTypeItems then
    begin
    AItem.Price := ItemBase[TItemEnum(AItem.ItemID)].Price + APrice +
    Round(AItem.Durability * 4.7);
    case AItem.Effect of
    tfCursed:
    AItem.Price := AItem.Price div 2;
    tfBlessed:
    AItem.Price := AItem.Price * 2;
    end;
    Exit;
    end; }
  // Price
  if (ItemBase[TItemEnum(AItem.ItemID)].ItemType in IdentTypeItems) then
  begin
    AItem.Price := ItemBase[TItemEnum(AItem.ItemID)].Price + LSuffixPrice +
      LPrefixPrice + LBothAffixesBonus + Round(AItem.MaxDurability * 3.7) +
      Round(AItem.Defense * 4.8) + Round(AItem.MaxDamage * 5.6);
  end
  else
    AItem.Price := ItemBase[TItemEnum(AItem.ItemID)].Price;
  AItem.Price := AItem.Price + (AItem.Price * LPrefixPricePercent div 100);
end;

function TItems.ChItem(AItem: Item): boolean;
begin
  Result := (ItemBase[TItemEnum(AItem.ItemID)].ItemType in CorpseTypeItems) or
    (AItem.Stack > 1) or (AItem.Amount > 1) or (AItem.Identify = 0);
end;

function TItems.GetItemInfo(AItem: Item; IsManyItems: boolean = False;
  ACount: UInt = 0; IsShort: boolean = False; AIsShop: boolean = False): string;
const
  CBonusColor = 'Bonus';
var
  ID: Int;
  S, T, Level, D, C: string;
  IT: TItemType;
  V: UInt;
  LDefensePercent, LDamagePercent, LDurabilityPercent: integer;

  function GetAmount(): string;
  begin
    Result := Format('(%dx)', [AItem.Amount]);
  end;

  function ColorizeStat(const AText: string;
    const APrefixPercent: integer; const AIsRareSuffix: boolean): string;
  begin
    Result := AText;
    if APrefixPercent < 0 then
      Result := Terminal.Colorize(Result, 'Light Red')
    else if (APrefixPercent > 0) or AIsRareSuffix then
      Result := Terminal.Colorize(Result, CBonusColor);
  end;

  procedure AddEffect(const AEffect: TEffect; const Sign, Color: string;
  const RareColor: string = '');
  var
    Ef: TEffect;

    procedure Add(Color: string);
    var
      V: UInt;
    begin
      V := AItem.Value;
      if ((V > 0) or (Sign = '&')) then
        S := S + Items.GetInfo(Sign, V, Color, RareColor) + ' ';
    end;

  begin
    if (AEffect in AItem.Effects) then
    begin
      if (AEffect = efCraftAtr) then
      begin
        for Ef := CraftEffLow to Pred(CraftEffHigh) do
          Add(EfNameStr[Ef]);
        Exit;
      end;
      Add(Color);
    end;
  end;

begin
  AItem.Level := GetRequiredLevel(AItem);
  S := '';
  T := '';
  Level := '';
  Result := '';
  ID := AItem.ItemID;
  IT := ItemBase[TItemEnum(ID)].ItemType;
  // Level
  if (AItem.Level > Player.Attributes.Attrib[atLev].Value) or not
    Game.GetOption(apHdLevOfItem) then
    Level := GetLevel(AItem.Level);
  // Info
  if not IsManyItems then
  begin
    if (IT in RuneTypeItems + ScrollTypeItems) then
    begin
      V := ItemBase[TItemEnum(ID)].ManaCost;
      if (V > 0) then
        S := S + Items.GetInfo('-', V, 'Mana', '', AIsShop) + ' ';
    end;

    AddEffect(efMana, '+', 'Mana');
    AddEffect(efLife, '+', 'Life');
    AddEffect(efLight, '+', 'Light');
    AddEffect(efCharges, '+', 'Charges');
    AddEffect(efFood, '+', 'Food');
    AddEffect(efCurePoison, '+', 'Poison');
    AddEffect(efBloodlust, '+', 'Poison', 'Blood');
    AddEffect(efIdentification, '&', 'Ident', 'Dark Yellow');
    AddEffect(efAllIdentification, '&', 'Ident', 'Dark Yellow');
    AddEffect(efTownPortal, '&', 'Portal', 'Dark Green');
    AddEffect(efTeleportation, '&', 'Portal', 'Dark Green');
    AddEffect(efRepair, '+', 'Repair', 'Food');
    AddEffect(efPoisonWeapon, '+', 'Poison');
    AddEffect(efCraftStr, '&', 'Strength', 'Strength');
    AddEffect(efCraftDex, '&', 'Dexterity', 'Dexterity');
    AddEffect(efCraftWil, '&', 'Willpower', 'Willpower');
    AddEffect(efCraftPer, '&', 'Perception', 'Perception');
    AddEffect(efCraftAtr, '&', '', '');
    AddEffect(efPrmMana, '*', 'Mana');
    AddEffect(efPrmLife, '*', 'Life');
  end;
  // Amount
  if (AItem.Stack > 1) then
  begin
    if not (IT in NotInfoTypeItems) then
      S := AddItemInfo([Level, S]);
    if (AItem.Amount > 1) then
      S := S + GetAmount();
  end
  // Corpse
  else if (TItemEnum(ID) = itmCorpse) then
    S := ''
  // Light (Torch)
  else if (IT = itTorch) then
    S := S + Format('(%s%d/%d)', [UI.Icon(icTorch), AItem.Value,
      ItemBase[TItemEnum(ID)].Value])
  else
  begin
    if (AItem.SlotID = 0) then
    begin
      Level := Level + ' ' + S;
      S := '';
    end;
    LDefensePercent := 0;
    LDamagePercent := 0;
    LDurabilityPercent := 0;
    if (AItem.Prefix > 0) then
    begin
      LDefensePercent := PrefixBase[TPrefixEnum(AItem.Prefix)].DefensePercent;
      LDamagePercent := PrefixBase[TPrefixEnum(AItem.Prefix)].DamagePercent;
      LDurabilityPercent := PrefixBase[TPrefixEnum(AItem.Prefix)].DurabilityPercent;
    end;
    // Defense
    if (IT in ArmorTypeItems + JewelryTypeItems) then
    begin
      if (AItem.Defense > 0) then
        T := Format('%s%d', [UI.Icon(icShield), AItem.Defense]);
      T := ColorizeStat(T, LDefensePercent,
        (AItem.Identify > 0) and (TSuffixEnum(AItem.Identify) in DefenseSuffixes));
    end;
    // Damage
    if (IT in WeaponTypeItems + JewelryTypeItems) then
    begin
      if (AItem.MinDamage > 0) then
        T := Format('%s%d-%d', [UI.Icon(icSword), AItem.MinDamage,
          AItem.MaxDamage]);
      T := ColorizeStat(T, LDamagePercent,
        (AItem.Identify > 0) and (TSuffixEnum(AItem.Identify) in DamageSuffixes));
    end;
    // Arrows (Quiver)
    if (IT = itQuiver) then
    begin
      T := Format('%s%d/%d', [UI.Icon(icArrow), AItem.Value,
        ItemBase[TItemEnum(ID)].Value + Items.GetBonus(AItem, btQuiverCap)]);
      T := ColorizeStat(T, 0,
        (AItem.Identify > 0) and (TSuffixEnum(AItem.Identify) in QuiverCapacitySuffixes));
    end;
    // Charges (Wand)
    if (IT = itWand) then
    begin
      C := Format('%s%d/%d', [UI.Icon(icCharg), AItem.Value,
        ItemBase[TItemEnum(ID)].Value + Items.GetBonus(AItem, btWandCap)]);
      C := ColorizeStat(C, 0,
        (AItem.Identify > 0) and (TSuffixEnum(AItem.Identify) in WandCapacitySuffixes));
    end;
    // Venom (Dagger)
    if (IT in DaggerTypeItems) and (AItem.Value > 0) then
    begin
      C := Format('%s%d', [UI.Icon(icSword) + UI.Icon(icDrop), AItem.Value]);
      C := Terminal.Colorize(C, 'Poison');
    end;

    if (AItem.Bonus[0] > 0) then
    begin
      if (Items.GetBonus(AItem, btVis) > 0) then
        Level := Level + ' ' + Items.GetInfo('x', Items.GetBonus(AItem, btVis),
          'Vision', CBonusColor);
      if (Items.GetBonus(AItem, btLife) > 0) then
        Level := Level + ' ' + Items.GetInfo('*', Items.GetBonus(AItem, btLife),
          'Life', CBonusColor);
      if (Items.GetBonus(AItem, btMana) > 0) then
        Level := Level + ' ' + Items.GetInfo('*', Items.GetBonus(AItem, btMana),
          'Mana', CBonusColor);
      if (Items.GetBonus(AItem, btExtraGold) > 0) then
        Level := Level + ' ' + Items.GetInfo('x',
          Items.GetBonus(AItem, btExtraGold), 'Gold', CBonusColor);
    end;
    if (AItem.Bonus[1] > 0) then
    begin
      if (Items.GetBonus(AItem, btStr) > 0) then
        Level := Level + ' ' + Items.GetInfo('*', Items.GetBonus(AItem, btStr),
          'Strength', CBonusColor);
      if (Items.GetBonus(AItem, btDex) > 0) then
        Level := Level + ' ' + Items.GetInfo('*', Items.GetBonus(AItem, btDex),
          'Dexterity', CBonusColor);
      if (Items.GetBonus(AItem, btWil) > 0) then
        Level := Level + ' ' + Items.GetInfo('*', Items.GetBonus(AItem, btWil),
          'Willpower', CBonusColor);
      if (Items.GetBonus(AItem, btPer) > 0) then
        Level := Level + ' ' + Items.GetInfo('*', Items.GetBonus(AItem, btPer),
          'Perception', CBonusColor);
    end;
    if (AItem.Bonus[2] > 0) then
    begin
      if (Items.GetBonus(AItem, btReLife) > 0) then
        Level := Level + ' ' + Items.GetInfo('@',
          Items.GetBonus(AItem, btReLife), 'Life', CBonusColor);
      if (Items.GetBonus(AItem, btReMana) > 0) then
        Level := Level + ' ' + Items.GetInfo('@',
          Items.GetBonus(AItem, btReMana), 'Mana', CBonusColor);
      if (Items.GetBonus(AItem, btLifeAfEachKill) > 0) then
        Level := Level + ' ' + Items.GetInfo('x',
          Items.GetBonus(AItem, btLifeAfEachKill), 'Life', CBonusColor);
      if (Items.GetBonus(AItem, btManaAfEachKill) > 0) then
        Level := Level + ' ' + Items.GetInfo('x',
          Items.GetBonus(AItem, btManaAfEachKill), 'Mana', CBonusColor);
    end;
    // Durability
    D := '';
    if IT in SmithTypeItems + QuiverTypeItems then
    begin
      D := Format('%s%d/%d', [UI.Icon(icHammer), AItem.Durability,
        AItem.MaxDurability]);
      D := ColorizeStat(D, LDurabilityPercent,
        (AItem.Identify > 0) and (TSuffixEnum(AItem.Identify) in DurabilitySuffixes));
    end;
    S := S + AddItemInfo([Level, T, C, D]);

    if ((AItem.Identify = 0) or Player.Look) then
      S := '';
  end;
  Result := Trim(Format('%s %s', [Items.GetName(AItem), S]));
  if (IT = itBook) and (AItem.Value > 0) then
    Result := Result + ' ' + Terminal.Colorize(Format('{%s}',
      [GetSpellData(TSpellEnum(AItem.Value)).Description]), 'Gray');
  // Map's item
  if (IsManyItems or (ACount > 0)) then
  begin
    if Player.Look or IsShort then
      S := '';
    S := Game.IfThen(AItem.Amount > 1, GetAmount(), '');
    S := GetCapit(GetDescAn(Trim(Items.GetName(AItem, IsShort) + ' ' + S)));
    if IsManyItems then
    begin
      Result := Format('Several items (%dx) are lying here (%s).', [ACount, S]);
    end
    else
      Result := Format('%s is lying here.', [S]);
  end;
  if Mode.Wizard and Game.ShowID then
    Result := Result + Format(' ID: %d', [ID]);
end;

class procedure TItems.Make(ID: UInt; var AItem: Item);
var
  I: UInt;

  function IsIdentify(const AEligible, AAlways: TSetOfItem): boolean;
  begin
    Result := False;
    if (ItemBase[TItemEnum(ID)].ItemType in AEligible) then
      Result := (Math.RandomRange(0, 4) = 0) or
        (ItemBase[TItemEnum(ID)].ItemType in AAlways);
  end;

begin
  Items_Clear_Item(AItem);
  AItem.ItemID := ID;
  AItem.SlotID := Ord(ItemBase[TItemEnum(ID)].SlotType);
  AItem.Stack := ItemBase[TItemEnum(ID)].MaxStack;
  AItem.Level := GetRequiredLevel(TItemEnum(ID));
  // Color
  AItem.Color := ItemBase[TItemEnum(ID)].Color;
  // AItem.Color := Math.RandomRange($FF888888, $FFFFFFFF);
  // Effects
  AItem.Effects := ItemBase[TItemEnum(ID)].Effects;
  // Value
  AItem.Value := ItemBase[TItemEnum(ID)].Value;
  // Defense
  if (AItem.Stack = 1) and (ItemBase[TItemEnum(ID)].Defense.Min > 0) then
    AItem.Defense := Math.EnsureRange(Math.RandomRange(
      ItemBase[TItemEnum(ID)].Defense.Min, ItemBase[TItemEnum(ID)].Defense.Max + 1),
      1, UIntMax)
  else
    AItem.Defense := 0;
  // Damage
  if (AItem.Stack = 1) and (ItemBase[TItemEnum(ID)].Damage.MinDamage.Min > 0) then
    AItem.MinDamage := Math.EnsureRange(
      Math.RandomRange(ItemBase[TItemEnum(ID)].Damage.MinDamage.Min,
      ItemBase[TItemEnum(ID)].Damage.MinDamage.Max + 1), 1, UIntMax - 1)
  else
    AItem.MinDamage := 0;
  if (AItem.Stack = 1) and (ItemBase[TItemEnum(ID)].Damage.MaxDamage.Min > 0) then
    AItem.MaxDamage := Math.EnsureRange(
      Math.RandomRange(ItemBase[TItemEnum(ID)].Damage.MaxDamage.Min,
      ItemBase[TItemEnum(ID)].Damage.MaxDamage.Max + 1), 2, UIntMax)
  else
    AItem.MaxDamage := 0;
  // Durability
  if (AItem.Stack = 1) then
    AItem.MaxDurability := Math.EnsureRange(Math.RandomRange(
      ItemBase[TItemEnum(ID)].MaxDurability - 5, ItemBase[TItemEnum(ID)].MaxDurability +
      6), 10, UIntMax)
  else
    AItem.MaxDurability := 0;
  AItem.Durability := AItem.MaxDurability;
  // Clear Bonuses
  for I := 0 to BonusCount - 1 do
    AItem.Bonus[I] := 0;
  // Price
  CalcItem(AItem);
  // Affix
  AItem.Identify := Math.IfThen(IsIdentify(IdentTypeItems,
    AllwaysIdentTypeItems), 0, -1);
  AItem.Prefix := Math.IfThen(IsIdentify(PrefixTypeItems, []), 0, -1);
  if ItemBase[TItemEnum(ID)].ItemType = itBook then
    AItem.Identify := 0;
end;

procedure TItems.Add(AZ: TMapEnum; AX: Int = -1; AY: Int = -1;
  AID: Int = -1; IsRare: boolean = False);
var
  I, ID, FX, FY: UInt;
  FItem: Item;
  Value: Int;
  IT: TItemType;
  MinGold, MaxGold: integer;
begin
  I := 0;
  repeat
    if (AID >= 0) then
      ID := AID
    else
      ID := Math.RandomRange(0, Ord(High(TItemEnum)) + 1);
    if (AX >= 0) then
      FX := AX
    else
      FX := Math.RandomRange(1, UIntMax - 1);
    if (AY >= 0) then
      FY := AY
    else
      FY := Math.RandomRange(1, UIntMax - 1);
    if (I >= UIntMax) then
    begin
      ID := Ord(itmGold);
      Break;
    end;
    Inc(I);
  until (Map.GetTileEnum(FX, FY, AZ) in SpawnTiles) and
    (AZ in ItemBase[TItemEnum(ID)].Deep);
  IT := ItemBase[TItemEnum(ID)].ItemType;
  if ((AID < 0) and (IT in NotDropTypeItems)) then
    Exit;
  // Rare
  if not IsRare and ItemBase[TItemEnum(ID)].Rare then
  begin
    Add(AZ, AX, AY, AID, Math.RandomRange(0, Math.IfThen(Mode.Wizard, 1, 9)) = 0);
    if not Mode.Wizard then
      Exit;
  end;

  Make(ID, FItem);
  FItem.Amount := 1;
  FItem.MapID := Ord(AZ);
  case IT of
    itCoin:
    begin
      MinGold := Sqr(Ord(AZ) + 1);
      MaxGold := MinGold * (5 - Ord(Game.Difficulty));

      // Base roll
      FItem.Amount := Math.RandomRange(MinGold, MaxGold) + 1;

      // Treasure Hunter
      for I := 1 to Player.Talents.GetLevel(tlTreasure_Hunter) do
      begin
        Value := Math.RandomRange(MinGold, MaxGold) + 1;
        if Value > FItem.Amount then
          FItem.Amount := Value;
      end;


      // Extra Gold from Monsters
      if (Player.Attributes.Attrib[atExtraGold].Value > 0) then
      begin
        Value := FItem.Amount + Player.Attributes.Attrib[atExtraGold].Value;
        FItem.Amount := Value.Percent(FItem.Amount);
      end;
    end;
    itArrow:
      FItem.Amount := Math.RandomRange(5, 16);
  end;
  if ((FItem.Stack = 1) and (IT in WeaponTypeItems + ArmorTypeItems)) then
    FItem.Durability := Math.RandomRange(FItem.MaxDurability div 4,
      FItem.MaxDurability) + 1;
  FItem.X := FX;
  FItem.Y := FY;
  FItem.Equipment := 0;
  AddItemToDungeon(FItem);
end;

procedure TItems.Loot(const AX, AY: UInt; AItemEnum: TItemEnum);
begin
  Add(Map.Current, AX, AY, Ord(AItemEnum));
end;

procedure TItems.Loot(const AX, AY: UInt; AIsBoss: boolean);
var
  V, I: UInt;
const
  CLootRollRange = 10;
begin
  V := Math.IfThen(AIsBoss, Ord(Map.Current) + 9, Ord(Map.Current) + 2);
  for I := 1 to V do
  begin
    // Gold
    if (Math.RandomRange(0, CLootRollRange) >= 6) then
      LootGold(AX, AY);
    // Arrows
    if (Math.RandomRange(0, 100) >= 97) then
      LootArrows(AX, AY);
    { // Potion
      if ((Math.RandomRange(0, M) >= 7) or AIsBoss) then
      Loot(AX, AY, TItemEnum(Math.RandomRange(Ord(ivLesser_Healing_Potion),
      Ord(ivPotion_of_Full_Mana) + 1))); }
    // Scroll
    if ((Math.RandomRange(0, CLootRollRange) >= 8) or AIsBoss) then
      Loot(AX, AY, TItemEnum(Math.RandomRange(Ord(itmScroll_of_Minor_Healing),
        Ord(itmScroll_of_Town_Portal) + 1)));
    // Item
    if (Math.RandomRange(0, CLootRollRange) >= 9) then
      Add(Map.Current, AX, AY, -1, AIsBoss);
  end;
end;

procedure TItems.Render(AX, AY: UInt);
var
  MapID: UInt;
  I, Count: Int;
  FColor: cardinal;
  FSymbol: char;
  FItem: Item;
begin
  MapID := Ord(Map.Current);
  Count := Items_Dungeon_GetMapCount(MapID);
  for I := Count - 1 downto 0 do
  begin
    FItem := Items_Dungeon_GetMapItem(MapID, I);
    if (Map.GetTileEnum(FItem.X, FItem.Y, Map.Current) = teStash) then
      Continue;
    if not Map.InView(FItem.X, FItem.Y) or (not Mode.Wizard and not
      Map.GetFOV(FItem.X, FItem.Y)) then
      Continue;
    X := FItem.X - Player.X + AX + View.Left;
    Y := FItem.Y - Player.Y + AY + View.Top;
    if not Mode.Wizard and (Player.GetDist(FItem.X, FItem.Y) > Player.Vision) then
    begin
      FColor := clFog;
      FSymbol := '?';
    end
    else
    begin
      FColor := FItem.Color; // ItemBase[TItemEnum(FItem.ItemID)].Color;
      FSymbol := ItemBase[TItemEnum(FItem.ItemID)].Symbol;
    end;
    Terminal.Print(X, Y, FSymbol, FColor, 0);
  end;
end;

constructor TItems.Create;
var
  I: TItemEnum;
  P: Pointer;
begin
  Items_Open();
  P := TypeInfo(TItemEnum);
  for I := Low(TItemEnum) to High(TItemEnum) do
    FItemName[I] := GetEnumName(P, Ord(I)).GetName('itm');
end;

destructor TItems.Destroy;
begin
  Items_Close();
  inherited;
end;

function TItems.StrToItemEnum(const S: string): TItemEnum;
var
  P: Pointer;
begin
  P := TypeInfo(TItemEnum);
  Result := TItemEnum(GetEnumValue(P, 'itm' + S));
end;

function TItems.GetName(I: TItemEnum): string;
begin
  Result := FItemName[I];
end;

function TItems.GetSlotName(const SlotType: TSlotType): string;
const
  CSlotName: array [TSlotType] of string = ('', 'Head', 'Torso', 'Hands', 'Feet',
    'Main Hand', 'Off-Hand', 'Ranged', 'Quiver', 'Neck', 'Finger', 'Spellbook',
    'In Hands');
begin
  Result := Terminal.Colorize(Format('{%s}', [CSlotName[SlotType]]),
    Terminal.GetColorFromIni('Equip'));
end;

function TItems.GetPrice(Price: Int; F: boolean = False): string;
var
  Color: string;
begin
  if (F or (Player.Gold >= Price)) then
    Color := 'lighter yellow'
  else
    Color := 'light red';
  Result := Terminal.Colorize(UI.Icon(icGold) + Price.ToString, Color);
end;

function TItems.GetLevel(L: UInt): string;
var
  Color: string;
begin
  if (L > Player.Attributes.Attrib[atLev].Value) then
    Color := 'Light Red'
  else
    Color := 'Gray';
  Result := Terminal.Colorize(Format('%s%d', [UI.Icon(icElixir), L]), Color);
end;

function TItems.GetInfo(Sign: string; Value: UInt; Color: string;
  RareColor: string = ''; AIgnoreAvailability: boolean = False): string;
var
  S, P: string;
begin
  S := '';
  P := '';
  Result := '';
  if (Sign = '*') then
    Sign := '';
  if (Sign = 'x') then
  begin
    Sign := '';
    S := UI.Icon(icPlus);
  end;
  if (Sign = '@') then
  begin
    Sign := '';
    S := UI.Icon(icElixir);
  end;
  if (Color = 'Life') then
    S := S + UI.Icon(icLife);
  if (Color = 'Light') then
    S := S + UI.Icon(icTorch);
  if (Color = 'Mana') then
  begin
    if not AIgnoreAvailability and
      ((Player.Attributes.Attrib[atMana].Value < Value) and (Sign <> '+')) then
      Color := 'NoMana';
    S := S + UI.Icon(icMana);
  end;
  if (Color = 'Food') then
    S := UI.Icon(icFood);
  if (Color = 'Ident') then
    S := UI.Icon(icQuestion);
  if (Color = 'Portal') then
    S := UI.Icon(icFlag);
  if (Color = 'Poison') then
    S := UI.Icon(icDrop);
  if (Color = 'Arrow') then
    S := UI.Icon(icArrow);
  if (Color = 'Vision') then
    S := S + UI.Icon(icVision);
  if (Color = 'Repair') then
    S := UI.Icon(icHammer);
  if (Color = 'Charges') then
    S := UI.Icon(icCharg);
  if (Color = 'Strength') then
    S := UI.Icon(icStr);
  if (Color = 'Dexterity') then
    S := UI.Icon(icDex);
  if (Color = 'Willpower') then
    S := UI.Icon(icBook);
  if (Color = 'Perception') then
    S := UI.Icon(icPer);
  if (Color = 'Gold') then
  begin
    S := S + UI.Icon(icGold);
    P := '%';
  end;
  if (RareColor <> '') then
    Color := RareColor;
  if (Sign = '&') then
  begin
    Result := Trim(Terminal.Colorize(S, Color));
    Exit;
  end;
  if (Value > 0) then
    Result := Trim(Terminal.Colorize(Format('%s%s%d%s',
      [S, Sign, Value, P]), Color));
end;

function TItems.GetIcon(AValue: UInt; AIcon: string): string;
begin
  Result :=  Items.GetInfo('', AValue, AIcon);
end;

function TItems.RenderInvItem(const AX, AY, I: Int; AItem: Item;
  IsAdvInfo: boolean = False; IsRender: boolean = True;
  PriceType: TPriceType = ptNone): string;
var
  S: string;
  D: TItemBase;
  RepairCost: UInt;
  LColor: string;
const
  CPricePlaceholder = '------';
  CPriceColumnWidth = Length(CPricePlaceholder) + 1;

  function GetRedPrice(Price: UInt): string;
  begin
    Result := Terminal.Colorize(UI.Icon(icGold) + Price.ToString, 'Light Red');
  end;

  function GetDisplayPrice(const APrice: UInt): UInt;
  begin
    if (AItem.Identify = 0) then
      Result := ItemBase[TItemEnum(AItem.ItemID)].Price div 10
    else
      Result := APrice;
  end;

begin
  Result := '';
  D := ItemBase[TItemEnum(AItem.ItemID)];
  if (AItem.ItemID = Ord(itmGold)) then
    LColor := 'Inactive'
  else
    LColor := Game.IfThen(AItem.Equipment > 0, 'Equip', 'Key');
  Terminal.Print(AX - 4, AY + I, UI.KeyToStr(Chr(I + Ord('A')), '', LColor));

  if IsRender then
  begin
    Terminal.ForegroundColor(AItem.Color);
    Terminal.Print(AX, AY + I, D.Symbol);
  end
  else
    Result := Result + D.Symbol + ' ';

  Terminal.ForegroundColor(clLightGray);
  if (IsAdvInfo and (not Game.IsRenderTimeoutActive)) then
  begin
    S := '';
    if (D.SlotType <> stNone) and (AItem.Equipment > 0) then
      S := GetSlotName(D.SlotType);
  end;
  if (S <> '') then
    S := Items.GetItemInfo(AItem, False, 0, True, PriceType = ptBuy) + ' ' + S
  else
    S := Trim(Items.GetItemInfo(AItem, False, 0, True, PriceType = ptBuy));

  if IsRender then
  begin
    Terminal.Print(AX + 2, AY + I, S);
    S := '';
    case PriceType of
      ptSell:
      begin
        S := CPricePlaceholder;
        if Player.CanSellItem(AItem) then
        begin
          S := GetPrice(Player.GetSellPrice(AItem) * AItem.Amount, True);
          if (AItem.Equipment > 0) then
            S := GetRedPrice(Player.GetSellPrice(AItem) * AItem.Amount);
        end;
      end;
      ptBuy:
      begin
        S := GetPrice(GetDisplayPrice(AItem.Price));
      end;
      ptRepair:
      begin
        S := CPricePlaceholder;
        if ((AItem.Stack = 1) and (AItem.Amount = 1) and (Items.Index = 0)) then
        begin
          RepairCost := (AItem.MaxDurability - AItem.Durability) * 10;
          if (RepairCost > 0) then
            S := GetPrice(RepairCost);
        end;
      end;
      else
        if not Player.IsOnStash and (AItem.Price > 0) and Game.GetOption(apShPrice) then
          S := GetPrice(GetDisplayPrice(AItem.Price), True);
    end;
    if Game.IsRenderTimeoutActive then
      Terminal.Print(Status.Left - CPriceColumnWidth, AY + I, S)
    else
      Terminal.Print(Screen.Width - CPriceColumnWidth, AY + I, S);
  end
  else
    Result := Result + S;
end;

function TItems.GetBonus(const AItem: Item; const BonusType: TBonusType): uint8;
begin
  case BonusType of
    btLife:
      Result := uint8(AItem.Bonus[0] shr 24);
    btMana:
      Result := uint8(AItem.Bonus[0] shr 16);
    btVis:
      Result := uint8(AItem.Bonus[0] shr 8);
    btExtraGold:
      Result := uint8(AItem.Bonus[0]);
    btStr:
      Result := uint8(AItem.Bonus[1] shr 24);
    btDex:
      Result := uint8(AItem.Bonus[1] shr 16);
    btWil:
      Result := uint8(AItem.Bonus[1] shr 8);
    btPer:
      Result := uint8(AItem.Bonus[1]);
    btReLife:
      Result := uint8(AItem.Bonus[2] shr 24);
    btReMana:
      Result := uint8(AItem.Bonus[2] shr 16);
    btLifeAfEachKill:
      Result := uint8(AItem.Bonus[2] shr 8);
    btManaAfEachKill:
      Result := uint8(AItem.Bonus[2]);
    btQuiverCap:
      Result := uint8(AItem.Bonus[3] shr 24);
    btWandCap:
      Result := uint8(AItem.Bonus[3] shr 16);
    else
      Result := 0;
  end;
end;

procedure TItems.SetBonus(var AItem: Item; const BonusType: TBonusType;
  const Value: uint8);
var
  V: array [0 .. 3] of uint8;
  I: cardinal;
begin
  if (BonusType = btQuiverCap) then
  begin
    AItem.Bonus[3] := (AItem.Bonus[3] and $00FFFFFF) or (cardinal(Value) shl 24);
    Exit;
  end;
  if (BonusType = btWandCap) then
  begin
    AItem.Bonus[3] := (AItem.Bonus[3] and $FF00FFFF) or (cardinal(Value) shl 16);
    Exit;
  end;
  if (BonusType in [btStr .. btPer]) then
  begin
    V[0] := GetBonus(AItem, btStr);
    V[1] := GetBonus(AItem, btDex);
    V[2] := GetBonus(AItem, btWil);
    V[3] := GetBonus(AItem, btPer);
  end;
  if (BonusType in [btLife .. btExtraGold]) then
  begin
    V[0] := GetBonus(AItem, btLife);
    V[1] := GetBonus(AItem, btMana);
    V[2] := GetBonus(AItem, btVis);
    V[3] := GetBonus(AItem, btExtraGold);
  end;
  if (BonusType in [btReLife .. btManaAfEachKill]) then
  begin
    V[0] := GetBonus(AItem, btReLife);
    V[1] := GetBonus(AItem, btReMana);
    V[2] := GetBonus(AItem, btLifeAfEachKill);
    V[3] := GetBonus(AItem, btManaAfEachKill);
  end;

  case BonusType of
    btLife, btStr, btReLife:
      V[0] := Value;
    btMana, btDex, btReMana:
      V[1] := Value;
    btVis, btWil, btLifeAfEachKill:
      V[2] := Value;
    btExtraGold, btPer, btManaAfEachKill:
      V[3] := Value;
  end;

  I := (V[0] shl 24) or (V[1] shl 16) or (V[2] shl 8) or V[3];

  case BonusType of
    btLife .. btExtraGold:
      AItem.Bonus[0] := I;
    btStr .. btPer:
      AItem.Bonus[1] := I;
    btReLife .. btManaAfEachKill:
      AItem.Bonus[2] := I;
  end;
end;

function TItems.AddItemInfo(V: array of string): string;
var
  I: UInt;
begin
  Result := '';
  for I := 0 to Length(V) - 1 do
    Result := Result + Trim(V[I]) + ' ';
  Result := Trim(Result);
  if (Result <> '') then
    Result := '[[' + Result + ']]';
  Result := SysUtils.StringReplace(Result, '  ', ' ', [rfReplaceAll]);
end;

procedure TItems.AddItemToDungeon(AItem: Item);
var
  FItem: Item;
  I, FCount: Int;
begin
  // Add an item
  Items_Dungeon_AppendItem(AItem);
  // Sort all items on the tile
  FCount := Items_Dungeon_GetMapCountXY(AItem.MapID, AItem.X, AItem.Y);
  if (FCount = 1) then
    Exit;
  for I := 0 to FCount - 1 do
  begin
    FItem := Items_Dungeon_GetMapItemXY(AItem.MapID, I, AItem.X, AItem.Y);
    if (ItemBase[TItemEnum(FItem.ItemID)].ItemType in CorpseTypeItems) then
      if (Items_Dungeon_DeleteMapItemXY(AItem.MapID, I, AItem.X,
        AItem.Y, FItem) > 0) then
        Items_Dungeon_AppendItem(FItem);
  end;
end;

procedure TItems.AddItemToInv(AItemEnum: TItemEnum; AAmount: Int = 1;
  EqFlag: boolean = False; IdFlag: boolean = False; SufID: UInt = 0);
var
  FItem, LRemainingItem: Item;
  LAmount, LX, LY: Int;
begin
  if (AAmount <= 0) then
    Exit;
  Make(Ord(AItemEnum), FItem);
  FItem.Amount := AAmount;
  FItem.Equipment := IfThen(EqFlag, 1, 0);
  if IdFlag and (FItem.Identify = 0) then
    Items.Identify(FItem, True, False, SufID);
  LAmount := Min(FItem.Amount, Items_Inventory_GetCapacity(FItem));
  LRemainingItem := FItem;
  Dec(LRemainingItem.Amount, LAmount);
  FItem.Amount := LAmount;
  Items_Inventory_AppendItem(FItem);
  if LRemainingItem.Amount > 0 then
  begin
    LRemainingItem.MapID := Ord(Map.Current);
    LRemainingItem.X := Player.X;
    LRemainingItem.Y := Player.Y;
    if LRemainingItem.Amount <= Items_Dungeon_GetCapacity(LRemainingItem) then
      AddItemToDungeon(LRemainingItem)
    else
      for LX := 0 to UIntMax do
        for LY := 0 to UIntMax do
          if Map.GetTileEnum(LX, LY, Map.Current) in FreeTiles then
          begin
            LRemainingItem.X := LX;
            LRemainingItem.Y := LY;
            if LRemainingItem.Amount <= Items_Dungeon_GetCapacity(LRemainingItem) then
            begin
              AddItemToDungeon(LRemainingItem);
              Exit;
            end;
          end;
  end;
end;

procedure TItems.AddItemToInv(Index: Int = 0; AFlag: boolean = False);
var
  FItem, LRemainingItem: Item;
  MapID, FCount, LCapacity, LPickupAmount: Int;
begin
  MapID := Ord(Map.Current);
  FCount := Items_Dungeon_GetMapCountXY(MapID, Player.X, Player.Y);
  if (Index < 0) or (Index >= FCount) then
    Exit;

  FItem := Items_Dungeon_GetMapItemXY(MapID, Index, Player.X, Player.Y);
  if (ItemBase[TItemEnum(FItem.ItemID)].ItemType = itArrow) then
  begin
    Player.PickUpArrows(MapID, Index, FItem);
    Exit;
  end;
  LCapacity := Items_Inventory_GetCapacity(FItem);
  LPickupAmount := Min(FItem.Amount, LCapacity);
  if (LPickupAmount <= 0) then
  begin
    if not AFlag then
      MsgLog.Add('Your backpack is full!');
    Exit;
  end;
  if (FItem.Stack > 1) and (FItem.Amount > 1) and not AFlag then
  begin
    Player.SetAmountScene(False, Index, LPickupAmount);
    Exit;
  end;
  if (LPickupAmount < FItem.Amount) then
  begin
    LRemainingItem := FItem;
    Dec(LRemainingItem.Amount, LPickupAmount);
    Items_Dungeon_SetMapItemXY(MapID, Index, Player.X, Player.Y, LRemainingItem);
    FItem.Amount := LPickupAmount;
  end
  else if (Items_Dungeon_DeleteMapItemXY(MapID, Index, Player.X, Player.Y, FItem) <= 0) then
    Exit;
  begin
    Items_Inventory_AppendItem(FItem);
    if Player.IsOnStash then
    begin
      if (FItem.Amount = 1) then
        MsgLog.Add(Format('You took %s from the stash.', [Items.GetNameThe(FItem)]))
      else
        MsgLog.Add(Format('You took %s (%dx) from the stash.',
          [Items.GetNameThe(FItem), FItem.Amount]));
    end
    else
    begin
      if (FItem.Amount = 1) then
        MsgLog.Add(Format('You picked up %s.', [Items.GetNameThe(FItem)]))
      else
        MsgLog.Add(Format('You picked up %s (%dx).',
          [Items.GetNameThe(FItem), FItem.Amount]));
    end;
    // Statistics
    case ItemBase[TItemEnum(FItem.ItemID)].ItemType of
      itCoin:
        Player.Statictics.Inc(stCoinsLooted, FItem.Amount);
    end;
    Player.Wait;
    Player.Calc;
  end;
end;

function TItems.GetInventory: string;
var
  SL: TStringList;
  I, LCount: Int;
  LItem: Item;
  S: string;
begin
  Result := '';
  SL := TStringList.Create;
  try
    LCount := Items_Inventory_GetCount().InRange(ItemMax);
    for I := 0 to LCount - 1 do
    begin
      LItem := Items_Inventory_GetItem(I);
      S := Game.IfThen(LItem.Amount > 1, Format(' (%dx)', [LItem.Amount]), '');
      S := GetCapit(GetDescAn(Trim(Items.GetName(LItem, True) + S)));
      SL.Append(S);
    end;
    Result := SL.Text;
  finally
    FreeAndNil(SL);
  end;
end;

function TItems.GetItemEnum(AItemID: Int): TItemEnum;
begin
  Result := TItemEnum(AItemID);
end;

procedure TItems.LootGold(const AX, AY: UInt);
begin
  Loot(AX, AY, itmGold);
  if (Math.RandomRange(0, 4) = 0) then
  begin
    X := Map.EnsureRange(AX + (Math.RandomRange(0, 3) - 1));
    Y := Map.EnsureRange(AY + (Math.RandomRange(0, 3) - 1));
    if (Map.GetTileEnum(X, Y, Map.Current) in SpawnTiles) then
      Loot(X, Y, itmGold);
  end;
end;

procedure TItems.LootArrows(const AX, AY: UInt);
begin
  Loot(AX, AY, itmArrows);
end;

procedure TItems.RenderInventory(PriceType: TPriceType = ptNone);
var
  I, FCount: Int;
begin
  FCount := Items_Inventory_GetCount().InRange(ItemMax);
  for I := 0 to FCount - 1 do
    Items.RenderInvItem(5, 2, I, Items_Inventory_GetItem(I), True, True,
      PriceType);
end;

function TItems.Identify(var AItem: Item; IsNew: boolean = False;
  IsRare: boolean = False; Index: UInt = 0): boolean;
const
  CMaxAffixAttempts = 100;
var
  I: UInt;
  SB: TSuffixBase;
  PB: TPrefixBase;
  LAttempts: UInt;
  LNegativePrefix: boolean;
  LNewPrefix: boolean;

  function TryRare(const ARare: boolean): boolean;
  begin
    Result := False;
    if not IsRare and ARare then
    begin
      Identify(AItem, IsNew, Math.RandomRange(0, Math.IfThen(Mode.Wizard, 1, 9)) =
        0, Index);
      if not Mode.Wizard then
        Result := True;
    end;
  end;

begin
  Result := False;
  if ItemBase[TItemEnum(AItem.ItemID)].ItemType = itBook then
  begin
    if AItem.Identify = 0 then
    begin
      AItem.Identify := -1;
      AItem.Prefix := -1;
      Result := True;
    end;
    Exit;
  end;
  LNewPrefix := False;
  if (AItem.Prefix = 0) then
  begin
    LNewPrefix := True;
    LAttempts := 0;
    repeat
      Inc(LAttempts);
      I := Math.RandomRange(1, Ord(High(TPrefixEnum)) + 1);
      PB := PrefixBase[TPrefixEnum(I)];
      if ((AItem.Level < PB.Level.Min) or (AItem.Level > PB.Level.Max)) then
        Continue;
      if not (ItemBase[TItemEnum(AItem.ItemID)].ItemType in PB.Occurence) then
        Continue;
      // Rare
      if TryRare(PB.Rare) then
      begin
        Result := True;
        Exit;
      end;

      AItem.Prefix := I;
    until (AItem.Prefix > 0) or (LAttempts >= CMaxAffixAttempts);
    if (AItem.Prefix = 0) then
      AItem.Prefix := -1;
    Result := True;
  end;
  LNegativePrefix := (AItem.Prefix > 0) and
    Affixes.IsNegativePrefix(TPrefixEnum(AItem.Prefix));
  // Suffix
  if (AItem.Identify = 0) then
  begin
    if LNegativePrefix then
      AItem.Identify := -1
    else
    begin
      LAttempts := 0;
      repeat
        Inc(LAttempts);
        // Random suffix
        I := Math.RandomRange(1, Ord(High(TSuffixEnum)) + 1);
        if (Index > 0) then
          I := Index;
        SB := SuffixBase[TSuffixEnum(I)];
        // Level
        { if (ItemBase[TItemEnum(AItem.ItemID)].ItemType in OilTypeItems) then
          begin
          Lev := Player.Attributes.Attrib[atLev].Value;
          AItem.Level := Math.EnsureRange(Math.RandomRange(Lev - 1,
          Lev + 2), 1, 15);
          AItem.Price := AItem.Price * AItem.Level;
          end; }
        if ((AItem.Level < SB.Level.Min) or (AItem.Level > SB.Level.Max)) then
          Continue;

        if not (ItemBase[TItemEnum(AItem.ItemID)].ItemType in SB.Occurence) then
          Continue;
        // Rare
        if TryRare(SB.Rare) then
        begin
          Result := True;
          Exit;
        end;

        AItem.Identify := I;
        Affixes.DoSuffix(AItem);
        if IsNew then
        begin
          AItem.Durability := AItem.MaxDurability;
        end;
      until (AItem.Identify > 0) or (LAttempts >= CMaxAffixAttempts);
      if (AItem.Identify = 0) then
        AItem.Identify := -1;
    end;
    Result := True;
  end;
  if LNewPrefix and (AItem.Prefix > 0) then
    Affixes.DoPrefix(AItem);
end;

function TItems.GetName(AItem: Item; IsShort: boolean = False): string;
var
  LName, S: string;
  LIsNegativePrefix: boolean;
  LSpell: TSpellData;
begin
  LName := GetName(TItemEnum(AItem.ItemID));
  if (AItem.Identify = 0) and
    (ItemBase[TItemEnum(AItem.ItemID)].ItemType = itBook) then
  begin
    LSpell := GetSpellData(TSpellEnum(ItemBase[TItemEnum(AItem.ItemID)].Value));
    LName := GetSpellSchoolData(LSpell.School).Name + ' Book';
  end;

  LIsNegativePrefix := False;
  if (AItem.Prefix > 0) then
  begin
    LName := Affixes.GetPrefixName(TPrefixEnum(AItem.Prefix)) + ' ' + LName;
    LIsNegativePrefix := Affixes.IsNegativePrefix(TPrefixEnum(AItem.Prefix));
  end;

  if (AItem.Identify = 0) then
  begin
    if IsShort then
      S := ''
    else
      S := ' [[' + 'Unidentified' + ']]';
    Result := Terminal.Colorize(LName + S, 'Unidentified');
  end
  else
    case AItem.Identify of
      1 .. UIntMax:
      begin
        Result := LName + ' ' + Affixes.GetSuffixName(TSuffixEnum(AItem.Identify));
        if (AItem.Prefix > 0) then
          Result := Terminal.Colorize(Result, 'Legendary')
        else if (AItem.SlotID > 0) then
          Result := Terminal.Colorize(Result, 'Rare')
        else
          Result := Terminal.Colorize(Result, 'Flask');
      end
      else
      begin
        if (AItem.Prefix > 0) then
        begin
          if LIsNegativePrefix then
            Result := Terminal.Colorize(LName, 'Cursed')
          else
            Result := Terminal.Colorize(LName, 'Epic')
        end
        else
          Result := LName;
      end;
    end;
  { if ItemBase[TItemEnum(AItem.ItemID)].ItemType in OilTypeItems then
    case AItem.Effect of
    tfCursed:
    Result := Terminal.Colorize(_('Cursed') + ' ' + GetPureText(Result),
    'Cursed');
    tfBlessed:
    Result := Terminal.Colorize(_('Blessed') + ' ' + GetPureText(Result),
    'Blessed');
    end; }
end;

function TItems.GetNameThe(AItem: Item): string;
begin
  Result := GetDescThe(GetPureText(Items.GetName(AItem, True)));
end;

procedure TItems.DelCorpses;
var
  I: Int;
  M: TMapEnum;
  FItem: Item;
begin
  for M := Low(TMapEnum) to High(TMapEnum) do
  begin
    if (M = Map.Current) then
      Continue;
    for I := Items_Dungeon_GetMapCount(Ord(M)) - 1 downto 0 do
    begin
      FItem := Items_Dungeon_GetMapItem(Ord(M), I);
      if (ItemBase[TItemEnum(FItem.ItemID)].ItemType in CorpseTypeItems +
        FoodTypeItems) then
        if (Items_Dungeon_DeleteMapItem(Ord(M), I, FItem) > 0) then
          Continue;
    end;
  end;
end;

procedure TItems.AddPlants;
var
  I, FCount: Int;
  M: TMapEnum;
  FItem: Item;
begin
  for M := Low(TMapEnum) to High(TMapEnum) do
  begin
    FCount := Items_Dungeon_GetMapCount(Ord(M));
    for I := 0 to FCount - 1 do
    begin
      FItem := Items_Dungeon_GetMapItem(Ord(M), I);
      if (ItemBase[TItemEnum(FItem.ItemID)].ItemType in PlantTypeItems) then
      begin
        X := FItem.X + Math.RandomRange(0, 2);
        Y := FItem.Y + Math.RandomRange(0, 2);
        if (Map.InMap(X, Y) and (Map.GetTileEnum(X, Y, M) in SpawnTiles) and
          (M in ItemBase[TItemEnum(FItem.ItemID)].Deep)) then
          Loot(X, Y, TItemEnum(FItem.ItemID));
      end;
    end;
  end;
end;

procedure TItems.ClearAllGroundItems;
var
  Z: TMapEnum;
  X, Y, I, Count: Int;
  FItem: Item;
begin
  for Z := Low(TMapEnum) to High(TMapEnum) do
  begin
    for Y := 0 to UIntMax do
      for X := 0 to UIntMax do
      begin
        if Map.GetTileEnum(X, Y, Z) = teStash then Continue;

        Count := Items_Dungeon_GetMapCountXY(Ord(Z), X, Y);
        for I := Count - 1 downto 0 do
        begin
          FItem := Items_Dungeon_GetMapItemXY(Ord(Z), I, X, Y);

          if (ItemBase[TItemEnum(FItem.ItemID)].ItemType in PlantTypeItems) then
            Continue;

          Items_Dungeon_DeleteMapItemXY(Ord(Z), I, X, Y, FItem);
        end;
      end;
  end;
end;

initialization

  Items := TItems.Create;

finalization

  FreeAndNil(Items);

end.
