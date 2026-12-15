unit Trollhunter.Scenes;

interface

uses
  Classes,
  Trollhunter.Types,
  Trollhunter.Item.Common,
  Trollhunter.Game;

type
  TSceneEnum = (scTitle, scLoad, scHelp, scGame, scQuit, scWin, scInv,
    scDrop, scItems, scAmount, scPlayer, scStatistics, scDialog,
    scQuest, scSell, scRepair, scBuy, scCalendar, scDifficulty, scRest, scName,
    scSpellbook, scOptions, scTalents, scLearnedTalents, scIdentification,
    scEnchant, scRecharge, scClass, scRace, scStash, scStore, scDisenchant,
    scPoison, scDeath);

const
  SpellItemSelectionScenes: set of TSceneEnum = [scIdentification, scEnchant];

type
  TScene = class(TObject)
  private
    KStr: string;
  public
    CX, CY: Int;
    X, Y: Int;
    constructor Create;
    procedure Render; virtual; abstract;
    procedure AddLine(AHotKey, AText: string);
    procedure AddOption(AHotKey, AText: string; AOption: boolean;
      AColor: cardinal = $FFAAAAAA); overload;
    procedure Add(); overload;
    procedure Add(AText: string; AValue: Int); overload;
    procedure Add(AText: string; AValue: string; AColor: cardinal = $FF00FF00);
      overload;
    procedure Update(var Key: UInt); virtual; abstract;
    procedure AddKey(AKey, AStr: string; IsRender: boolean = False); overload;
    procedure AddKey(AKey, AStr, AAdvStr: string; IsRender: boolean = False);
      overload;
    procedure Title(S: string; F: boolean = True);
  end;

type
  TScenes = class(TScene)
  private
    FSceneEnum: TSceneEnum;
    FScene: array [TSceneEnum] of TScene;
    FPrevSceneEnum: TSceneEnum;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Render; override;
    procedure Update(var Key: UInt); override;
    property SceneEnum: TSceneEnum read FSceneEnum write FSceneEnum;
    property PrevSceneEnum: TSceneEnum read FPrevSceneEnum;
    function GetScene(I: TSceneEnum): TScene;
    procedure SetScene(ASceneEnum: TSceneEnum); overload;
    procedure SetScene(ASceneEnum, CurrSceneEnum: TSceneEnum); overload;
    property PrevScene: TSceneEnum read FPrevSceneEnum write FPrevSceneEnum;
    procedure GoBack;
  end;

var
  Scenes: TScenes = nil;

type
  TSceneBuy = class(TScene)
  public
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

type
  TSceneSell = class(TScene)
  public
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

type
  TSceneRepair = class(TScene)
  public
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

type
  TScenePoison = class(TScene)
  public
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

type
  TSceneLoad = class(TScene)
  public
    procedure Render; override;
  end;

type
  TSceneQuit = class(TScene)
  public
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

type
  TSceneAmount = class(TScene)
  public
    MaxAmount: Int;
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

type
  TSceneIdentification = class(TScene)
  public
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

type
  TSceneDisenchant = class(TScene)
  public
    procedure Render; override;
    procedure Update(var Key: UInt); override;
  end;

implementation

uses
  SysUtils,
  Math,
  Trollhunter.Dialog,
  Trollhunter.Terminal,
  Trollhunter.Player,
  BearLibTerminal,
  Trollhunter.Map,
  Trollhunter.Spell,
  Trollhunter.UI.Log,
  Trollhunter.Item,
  Trollhunter.Calendar,
  Trollhunter.Weather,
  Trollhunter.Item.Shop,
  Trollhunter.Spellbook,
  Trollhunter.UI.Logo,
  Trollhunter.Entity,
  Trollhunter.Creature,
  Trollhunter.UI,
  Trollhunter.Item.Dungeon,
  Trollhunter.Item.Inventory,
  Trollhunter.Quest,
  Trollhunter.Item.Affixes,
  Trollhunter.Helpers,
  Trollhunter.Scene.Enchant,
  Trollhunter.Scene.Recharge,
  Trollhunter.Scene.Name,
  Trollhunter.Scene.Rest,
  Trollhunter.Scene.Drop,
  Trollhunter.Scene.Victory,
  Trollhunter.Scene.Death,
  Trollhunter.Scene.Items,
  Trollhunter.Scene.RacesAndClasses,
  Trollhunter.Scene.Title,
  Trollhunter.Scene.Difficulty,
  Trollhunter.Scene.Quest,
  Trollhunter.Item.Types,
  Trollhunter.Scene.Statistics,
  Trollhunter.Scene.Player,
  Trollhunter.Scene.Options,
  Trollhunter.Scene.Game,
  Trollhunter.Scene.Stash,
  Trollhunter.Scene.Dialog,
  Trollhunter.Scene.Store,
  Trollhunter.Scene.Inventory,
  Trollhunter.Scene.Talents,
  Trollhunter.Scene.LearnedTalents,
  Trollhunter.Scene.Spellbook,
  Trollhunter.Scene.Calendar,
  Trollhunter.Scene.Help;

  { TScene }

procedure TScene.Add;
begin
  Inc(X);
  if (X > 2) then
  begin
    X := 1;
    Inc(Y);
  end;
end;

procedure TScene.AddOption(AHotKey, AText: string; AOption: boolean; AColor: cardinal);
begin
  Self.Add();
  Terminal.ForegroundColor(AColor);
  Terminal.Print(IfThen(X = 1, 2, CX + 2), Y, UI.KeyToStr(AHotKey) +
    ' ' + AText + ':', TK_ALIGN_LEFT);
  Terminal.ForegroundColor(clLightestBlue);
  Terminal.Print(Math.IfThen(X = 1, CX - 2, CX + (CX - 2)), Y,
    '[[' + Game.IfThen(AOption, 'X', ' ') + ']]', TK_ALIGN_RIGHT);
end;

constructor TScene.Create;
begin
  KStr := '';
end;

procedure TScene.Title(S: string; F: boolean);
begin
  X := 0;
  if not F then
    Inc(Y, 2);
  UI.Title(S, Y);
  Inc(Y, 2);
end;

procedure TScene.AddKey(AKey, AStr: string; IsRender: boolean = False);
begin
  KStr := KStr + UI.KeyToStr(AKey, AStr) + ' ';
  if (IsRender and (KStr <> '')) then
  begin
    Terminal.ForegroundColor(clDefault);
    Terminal.Print(Terminal.Window.Width div 2, Terminal.Window.Height - 2,
      Trim(Self.KStr), TK_ALIGN_CENTER);
    KStr := '';
  end;
end;

procedure TScene.AddKey(AKey, AStr, AAdvStr: string; IsRender: boolean = False);
var
  S: string;
begin
  if Mode.Game then
    S := AStr
  else
    S := AAdvStr;
  AddKey(AKey, S, IsRender);
end;

procedure TScene.AddLine(AHotKey, AText: string);
begin
  Terminal.Print(Math.IfThen(X = 1, 5, CX + 5), Y, UI.KeyToStr(AHotKey, AText),
    TK_ALIGN_LEFT);
  Self.Add();
end;

procedure TScene.Add(AText: string; AValue: Int);
begin
  Self.Add();
  Terminal.ForegroundColor(clWhite);
  Terminal.Print(IfThen(X = 1, 2, CX + 2), Y, AText + ':', TK_ALIGN_LEFT);
  Terminal.ForegroundColor(clGreen);
  Terminal.Print(IfThen(X = 1, CX - 2, CX + (CX - 2)), Y, AValue.ToString(),
    TK_ALIGN_RIGHT);
end;

procedure TScene.Add(AText: string; AValue: string; AColor: cardinal);
begin
  Self.Add();
  Terminal.ForegroundColor(clWhite);
  Terminal.Print(IfThen(X = 1, 2, CX + 2), Y, AText + ':', TK_ALIGN_LEFT);
  Terminal.ForegroundColor(AColor);
  Terminal.Print(IfThen(X = 1, CX - 2, CX + (CX - 2)), Y, AValue,
    TK_ALIGN_RIGHT);
end;

{ TScenes }

constructor TScenes.Create;
var
  I: TSceneEnum;
begin
  for I := Low(TSceneEnum) to High(TSceneEnum) do
    case I of
      scTitle:
        FScene[I] := TSceneTitle.Create;
      scLoad:
        FScene[I] := TSceneLoad.Create;
      scHelp:
        FScene[I] := TSceneHelp.Create;
      scGame:
        FScene[I] := TSceneGame.Create;
      scQuit:
        FScene[I] := TSceneQuit.Create;
      scWin:
        FScene[I] := TSceneVictory.Create;
      scInv:
        FScene[I] := TSceneInv.Create;
      scDrop:
        FScene[I] := TSceneDrop.Create;
      scPlayer:
        FScene[I] := TScenePlayer.Create;
      scAmount:
        FScene[I] := TSceneAmount.Create;
      scItems:
        FScene[I] := TSceneItems.Create;
      scStatistics:
        FScene[I] := TSceneStatistics.Create;
      scDialog:
        FScene[I] := TSceneDialog.Create;
      scBuy:
        FScene[I] := TSceneBuy.Create;
      scSell:
        FScene[I] := TSceneSell.Create;
      scRepair:
        FScene[I] := TSceneRepair.Create;
      scCalendar:
        FScene[I] := TSceneCalendar.Create;
      scDifficulty:
        FScene[I] := TSceneDifficulty.Create;
      scRest:
        FScene[I] := TSceneRest.Create;
      scName:
        FScene[I] := TSceneName.Create;
      scOptions:
        FScene[I] := TSceneOptions.Create;
      scSpellbook:
        FScene[I] := TSceneSpellbook.Create;
      scTalents:
        FScene[I] := TSceneTalents.Create;
      scLearnedTalents:
        FScene[I] := TSceneLearnedTalents.Create;
      scIdentification:
        FScene[I] := TSceneIdentification.Create;
      scQuest:
        FScene[I] := TSceneQuest.Create;
      scEnchant:
        FScene[I] := TSceneEnchant.Create;
      scRecharge:
        FScene[I] := TSceneRecharge.Create;
      scRace:
        FScene[I] := TSceneRace.Create;
      scClass:
        FScene[I] := TSceneClass.Create;
      scStash:
        FScene[I] := TSceneStash.Create;
      scStore:
        FScene[I] := TSceneStore.Create;
      scDisenchant:
        FScene[I] := TSceneDisenchant.Create;
      scPoison:
        FScene[I] := TScenePoison.Create;
      scDeath:
        FScene[I] := TSceneDeath.Create;
    end;
end;

destructor TScenes.Destroy;
var
  I: TSceneEnum;
begin
  for I := Low(TSceneEnum) to High(TSceneEnum) do
    FreeAndNil(FScene[I]);
  inherited;
end;

function TScenes.GetScene(I: TSceneEnum): TScene;
begin
  Result := FScene[I];
end;

procedure TScenes.GoBack;
begin
  Self.SceneEnum := FPrevSceneEnum;
end;

procedure TScenes.Render;
begin
  Terminal.BackgroundColor(clBackground);
  Terminal.ForegroundColor(clDefault);
  Terminal.Clear;
  if (FScene[SceneEnum] <> nil) then
  begin
    FScene[SceneEnum].CX := Terminal.Window.Width div 2;
    FScene[SceneEnum].CY := Terminal.Window.Height div 2;
    FScene[SceneEnum].Render;
  end;
end;

procedure TScenes.SetScene(ASceneEnum: TSceneEnum);
begin
  // The quit confirmation temporarily suspends the item-selection scene.
  if (Spellbook <> nil) and not (ASceneEnum in SpellItemSelectionScenes) and
    (ASceneEnum <> scQuit) then
    Spellbook.CancelPendingSpell;
  if (Player <> nil) and
    not (ASceneEnum in [scEnchant, scRecharge, scDisenchant, scQuit]) then
    Player.PendingItemMagicTraining := False;
  Game.RenderTimeout := Game.GetRenderTimeout();
  Game.ShowEffects := False;
  Self.SceneEnum := ASceneEnum;
  Render;
end;

procedure TScenes.SetScene(ASceneEnum, CurrSceneEnum: TSceneEnum);
begin
  FPrevSceneEnum := CurrSceneEnum;
  SetScene(ASceneEnum);
end;

procedure TScenes.Update(var Key: UInt);
begin
  if (FScene[SceneEnum] <> nil) then
  begin
    FScene[SceneEnum].Update(Key);
  end;
  case Key of
    TK_CLOSE:
    begin
      if (SceneEnum = scTitle) then
        Game.CanClose := True;
      if Mode.Game and not (SceneEnum in [scWin, scDeath, scQuit]) and
        not Player.IsDead then
        SetScene(scQuit, SceneEnum);
    end;
  end;
end;

{ TSceneLoad }

procedure TSceneLoad.Render;
begin
  Terminal.Print(CX, CY, 'Creating the world, please wait...',
    TK_ALIGN_CENTER);
end;

{ TSceneQuit }

procedure TSceneQuit.Render;
begin
  Logo.Render(False);
  Terminal.Print(CX, CY + 3, Format('Do you wish to quit? %s/%s',
    [UI.KeyToStr('Y'), UI.KeyToStr('N')]), TK_ALIGN_CENTER);
end;

procedure TSceneQuit.Update(var Key: UInt);
begin
  case Key of
    TK_Y:
      Game.CanClose := True;
    TK_ESCAPE, TK_N:
      Scenes.GoBack;
  end;
end;

{ TSceneAmount }

procedure TSceneAmount.Render;
var
  FItem: Item;
begin
  UI.Title('Enter amount');

  if Player.ItemIsDrop or Player.ItemIsSell then
    FItem := Items_Inventory_GetItem(Player.ItemIndex)
  else
    FItem := Items_Dungeon_GetMapItemXY(Ord(Map.Current), Player.ItemIndex,
      Player.X, Player.Y);

  MaxAmount := FItem.Amount;

  Terminal.Print(CX, CY, Format('%d/%dx', [Player.ItemAmount, FItem.Amount]),
    TK_ALIGN_LEFT);

  if Player.ItemIsSell then
    Terminal.Print(CX, CY + 1, Format('Sell for %d gold',
      [Player.GetSellPrice(FItem) * Player.ItemAmount]));

  AddKey('Esc', 'Close');
  AddKey('UP/W', 'More');
  AddKey('DOWN/X', 'Less');
  AddKey('Enter', 'Apply', True);
end;

procedure TSceneAmount.Update(var Key: UInt);

  procedure ChAmount(Value: Int);
  begin
    Player.ItemAmount := EnsureRange(Value, 1, MaxAmount);
    Render;
  end;

begin
  case Key of
    TK_ESCAPE: // Close
      if Player.ItemIsSell then
        Scenes.SetScene(scSell)
      else
        Scenes.SetScene(scGame);
    TK_ENTER, TK_KP_ENTER:
    begin
      if Player.ItemIsSell then
        Player.SellAmount(Player.ItemIndex)
      else if Player.ItemIsDrop then
        Player.DropAmount(Player.ItemIndex)
      else
        Player.PickUpAmount(Player.ItemIndex);
    end;
    TK_UP, TK_KP_8:
      ChAmount(Player.ItemAmount + 1);
    TK_DOWN, TK_KP_2:
      ChAmount(Player.ItemAmount - 1);
  end;
end;

{ TSceneSell }

procedure TSceneSell.Render;
begin
  case Player.SellMode of
    smPotions:
      UI.Title('Selling potions and elixirs ' + UI.GoldLeft(Player.Gold));
    smVenoms:
      UI.Title('Selling venoms ' + UI.GoldLeft(Player.Gold));
    smGems:
      UI.Title('Selling gems and trophies ' + UI.GoldLeft(Player.Gold));
    smMagic:
      UI.Title('Selling books, staves, wands, orbs and magic stones ' + UI.GoldLeft(Player.Gold));
    smRunes:
      UI.Title('Selling scrolls and runes ' + UI.GoldLeft(Player.Gold));
    smFood:
      UI.Title('Selling food ' + UI.GoldLeft(Player.Gold));
  else
    UI.Title('Selling items ' + UI.GoldLeft(Player.Gold));
  end;

  UI.FromAToZ;
  Items.RenderInventory(ptSell);
  MsgLog.Render(2, True);

  AddKey('A-Z', 'Selling an item');
  AddKey('Esc', 'Close', True);
end;

procedure TSceneSell.Update(var Key: UInt);
begin
  case Key of
    TK_ESCAPE:
      // Close
      Scenes.SetScene(scDialog);
    TK_A .. TK_Z: // Selling an item
      Player.Sell(Key - TK_A);
    else
      Game.RenderTimeout := Game.GetRenderTimeout();
  end;
end;

{ TSceneBuy }

procedure TSceneBuy.Render;
begin
  UI.Title(Format('Buying at %s', [NPCName]) + ' ' + UI.GoldLeft(Player.Gold));

  UI.FromAToZ;
  Shops.Render;
  MsgLog.Render(2, True);

  AddKey('A-Z', 'Buy an item');
  AddKey('Esc', 'Close', True);
end;

procedure TSceneBuy.Update(var Key: UInt);
begin
  case Key of
    TK_ESCAPE:
      // Close
      Scenes.SetScene(scDialog);
    TK_A .. TK_Z: // Buy items
      Player.Buy(Key - TK_A);
    else
      Game.RenderTimeout := Game.GetRenderTimeout();
  end;
end;

{ TSceneRepair }

procedure TSceneRepair.Render;
begin
  UI.Title('Repairing items' + ' ' + UI.GoldLeft(Player.Gold), 1,
    clDarkestRed);

  UI.FromAToZ;
  Items.RenderInventory(ptRepair);
  MsgLog.Render(2, True);

  AddKey('A-Z', 'Repairing an item');
  AddKey('Esc', 'Close', True);
end;

procedure TSceneRepair.Update(var Key: UInt);
begin
  case Key of
    TK_ESCAPE:
      // Close
      Scenes.GoBack();
    TK_A .. TK_Z: // Repairing an item
      Player.RepairItem(Key - TK_A);
    else
      Game.RenderTimeout := Game.GetRenderTimeout();
  end;
end;

{ TScenePoison }

procedure TScenePoison.Render;
begin
  UI.Title('Poisoning a dagger', 1, clDarkestRed);

  UI.FromAToZ;
  Items.RenderInventory();
  MsgLog.Render(2, True);

  AddKey('A-Z', 'Poisoning a dagger');
  AddKey('Esc', 'Close', True);
end;

procedure TScenePoison.Update(var Key: UInt);
begin
  case Key of
    TK_ESCAPE:
      Scenes.GoBack();
    TK_A .. TK_Z:
      Player.PoisonItem(Key - TK_A);
    else
      Game.RenderTimeout := Game.GetRenderTimeout();
  end;
end;

{ TSceneIdentification }

procedure TSceneIdentification.Render;
begin
  UI.Title('Identification', 1, clDarkestRed);

  UI.FromAToZ();
  Items.RenderInventory();
  MsgLog.Render(2, True);

  AddKey('A-Z', 'Select an item');
  AddKey('Esc', 'Close', True);
end;

procedure TSceneIdentification.Update(var Key: UInt);
begin
  case Key of
    TK_ESCAPE:
    begin
      Spellbook.CancelPendingSpell;
      Scenes.SetScene(scInv);
    end;
    TK_A .. TK_Z:
      Player.IdentItem(Key - TK_A);
    else
      Game.RenderTimeout := Game.GetRenderTimeout();
  end;
end;

{ TSceneDisenchant }

procedure TSceneDisenchant.Render;
begin
  UI.Title('Disenchanting items', 1, clDarkestRed);

  UI.FromAToZ();
  Items.RenderInventory();
  MsgLog.Render(2, True);

  AddKey('A-Z', 'Select an item to disenchant');
  AddKey('Esc', 'Close', True);
end;

procedure TSceneDisenchant.Update(var Key: UInt);
begin
  case Key of
    TK_ESCAPE:
      Scenes.SetScene(scInv);
    TK_A .. TK_Z:
      Player.DisenchantItem(Key - TK_A);
    else
      Game.RenderTimeout := Game.GetRenderTimeout();
  end;
end;

initialization

  Scenes := TScenes.Create();

finalization

  FreeAndNil(Scenes);

end.
