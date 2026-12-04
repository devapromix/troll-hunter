unit Trollhunter.Player.Name;

interface

uses
  Trollhunter.Player.Races,
  Trollhunter.Player.Types;

function GetRandomPlayerName(): string;

implementation

uses
  SysUtils,
  Trollhunter.Player;

function GetRandomPlayerName(): string;
const
  // Human
  CHumanPrefix: array[0..20] of string = (
    'Al', 'Ar', 'Bal', 'Bel', 'Bor', 'Cal', 'Cor', 'Dan', 'Dar', 'Dor', 'El',
    'Gar', 'Hal', 'Jar', 'Kel', 'Lor', 'Mal', 'Nar', 'Tal', 'Val', 'Zar'
  );
  CHumanMaleSuffix: array[0..14] of string = (
    'ric', 'dor', 'mar', 'nar', 'rin', 'lan', 'gar', 'ian', 'ion',
    'ald', 'orn', 'vik', 'tur', 'mir', 'kan'
  );
  CHumanFemaleSuffix: array[0..14] of string = (
    'ia', 'elle', 'ina', 'ira', 'lyn', 'ria', 'ssa', 'tha', 'wen',
    'ara', 'essa', 'ora', 'eth', 'lia', 'mira'
  );

  // Elf
  CElfPrefix: array[0..19] of string = (
    'Ae', 'Ara', 'Cele', 'Elen', 'Far', 'Gal', 'Ili', 'Lae', 'Loth', 'Mae',
    'Nim', 'Quel', 'Sil', 'Thal', 'Ther', 'Ael', 'Eir', 'Leg', 'Mir', 'Syl'
  );
  CElfMaleSuffix: array[0..14] of string = (
    'ion', 'iel', 'las', 'dil', 'dir', 'rond', 'nor', 'mir', 'thal',
    'dor', 'wen', 'rin', 'orn', 'thar', 'ven'
  );
  CElfFemaleSuffix: array[0..14] of string = (
    'iel', 'wen', 'lith', 'riel', 'siel', 'eth', 'ina', 'ara', 'elle',
    'yssa', 'thia', 'essa', 'ora', 'via', 'yana'
  );

  // Gnome
  CGnomePrefix: array[0..19] of string = (
    'Bim', 'Cob', 'Dim', 'Fiz', 'Gim', 'Hob', 'Jix', 'Kip', 'Lim', 'Nix',
    'Pim', 'Quib', 'Rix', 'Spro', 'Tib', 'Wib', 'Zim', 'Bok', 'Fen', 'Pip'
  );
  CGnomeMaleSuffix: array[0..14] of string = (
    'ble', 'kin', 'wick', 'bert', 'nol', 'gle', 'rick', 'bin',
    'wig', 'nock', 'nub', 'tock', 'zap', 'fix', 'nix'
  );
  CGnomeFemaleSuffix: array[0..14] of string = (
    'bie', 'nie', 'sie', 'mie', 'vie', 'kie', 'lie', 'pie',
    'tie', 'wie', 'ella', 'ina', 'ette', 'ie', 'y'
  );

  // Dwarf
  CDwarfPrefix: array[0..19] of string = (
    'Bal', 'Bor', 'Dur', 'Thr', 'Grim', 'Thor', 'Kar', 'Bro', 'Gim', 'Khaz',
    'Nor', 'Ul', 'Vor', 'Bar', 'Dain', 'Grom', 'Krag', 'Mor', 'Rur', 'Thok'
  );
  CDwarfMaleSuffix: array[0..14] of string = (
    'in', 'or', 'un', 'ak', 'ok', 'rum', 'dor', 'gar', 'gor',
    'kan', 'kor', 'nar', 'nir', 'rok', 'dur'
  );
  CDwarfFemaleSuffix: array[0..14] of string = (
    'a', 'ina', 'ora', 'una', 'dis', 'hild', 'run', 'thra',
    'bera', 'dora', 'gund', 'ilda', 'kasa', 'mila', 'nara'
  );

var
  Prefix, Suffix: string;
begin
  case Player.HRace of
    rcHuman:
      begin
        Prefix := CHumanPrefix[Random(Length(CHumanPrefix))];
        if Player.Gender = gdMale then
          Suffix := CHumanMaleSuffix[Random(Length(CHumanMaleSuffix))]
        else
        begin
          Suffix := CHumanFemaleSuffix[Random(Length(CHumanFemaleSuffix))];
        end;
      end;

    rcElf:
      begin
        Prefix := CElfPrefix[Random(Length(CElfPrefix))];
        if Player.Gender = gdMale then
          Suffix := CElfMaleSuffix[Random(Length(CElfMaleSuffix))]
        else
        begin
          Suffix := CElfFemaleSuffix[Random(Length(CElfFemaleSuffix))];
        end;
      end;

    rcGnome:
      begin
        Prefix := CGnomePrefix[Random(Length(CGnomePrefix))];
        if Player.Gender = gdMale then
          Suffix := CGnomeMaleSuffix[Random(Length(CGnomeMaleSuffix))]
        else
        begin
          Suffix := CGnomeFemaleSuffix[Random(Length(CGnomeFemaleSuffix))];
        end;
      end;

    rcDwarf:
      begin
        Prefix := CDwarfPrefix[Random(Length(CDwarfPrefix))];
        if Player.Gender = gdMale then
          Suffix := CDwarfMaleSuffix[Random(Length(CDwarfMaleSuffix))]
        else
        begin
          Suffix := CDwarfFemaleSuffix[Random(Length(CDwarfFemaleSuffix))];
        end;
      end;
  else
    begin
      Result := 'Nameless';
      Exit;
    end;
  end;

  Result := Prefix + Suffix;

  if Length(Result) > 0 then
    Result[1] := UpCase(Result[1]);
end;

end.
