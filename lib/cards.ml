type debuff =
  | Poison
  | Weaken

type keyword =
  | Attack
  | Defend
  | Heal
  | Draw
  | Buff
  | Debuff of debuff

type rarity =
  | Common
  | Uncommon
  | Rare

type t = {
  name : string;
  energy : int;
  effects : (keyword * float) list;
  id : int;
}

let _make_card name energy effects = { name; energy; effects; id = -1337 }

let common1 =
  { name = "Attack"; energy = 0; effects = [ (Attack, 2.0) ]; id = 1 }

let common2 =
  { name = "Defend"; energy = 0; effects = [ (Defend, 4.0) ]; id = 2 }

let common3 =
  {
    name = "Take a Breath";
    energy = 0;
    effects = [ (Heal, 1.0); (Buff, 1.0) ];
    id = 3;
  }

let common4 =
  {
    name = "Drawn Blade";
    energy = 0;
    effects = [ (Attack, 3.0); (Draw, 1.0) ];
    id = 4;
  }

let common5 = { name = "Nick"; energy = 0; effects = [ (Attack, 1.0) ]; id = 5 }

let common6 =
  {
    name = "Shield Bash";
    energy = 0;
    effects = [ (Attack, 1.0); (Defend, 5.0) ];
    id = 6;
  }

let common7 =
  {
    name = "Poison Fumes";
    energy = 0;
    effects = [ (Debuff Poison, 8.0) ];
    id = 7;
  }

let uncommon1 =
  {
    name = "Riposte";
    energy = 0;
    effects = [ (Attack, 2.0); (Defend, 8.0) ];
    id = 8;
  }

let uncommon2 =
  {
    name = "Guarded Strike";
    energy = 0;
    effects = [ (Attack, 4.0); (Defend, 5.0) ];
    id = 9;
  }

let uncommon3 =
  { name = "Pot of Greed"; energy = 0; effects = [ (Draw, 2.0) ]; id = 10 }

let uncommon4 =
  { name = "Adrenaline"; energy = 0; effects = [ (Buff, 3.0) ]; id = 11 }

let uncommon5 =
  {
    name = "Second Wind";
    energy = 0;
    effects = [ (Buff, -1.0); (Heal, 5.0) ];
    id = 12;
  }

let uncommon6 =
  {
    name = "Paralytic Dart";
    energy = 0;
    effects = [ (Attack, 0.1); (Debuff Weaken, 3.0) ];
    id = 13;
  }

let rare1 =
  {
    name = "Falling Star";
    energy = 0;
    effects = [ (Attack, 10.0); (Debuff Weaken, 2.0) ];
    id = 14;
  }

let rare2 =
  {
    name = "Camel Blessing";
    energy = 0;
    effects = [ (Defend, 4.0); (Heal, 10.0) ];
    id = 15;
  }

let rare3 =
  {
    name = "Blood Ritual";
    energy = 0;
    effects = [ (Heal, -3.0); (Buff, 10.0); (Draw, 2.0) ];
    id = 16;
  }

let rare4 =
  { name = "Bulwark"; energy = 0; effects = [ (Defend, 20.0) ]; id = 17 }

let rare5 =
  {
    name = "Basilisk Poison";
    energy = 0;
    effects = [ (Debuff Poison, 15.0); (Debuff Weaken, 7.0) ];
    id = 18;
  }

let common_pool =
  [| common1; common2; common3; common4; common5; common6; common7 |]

let uncommon_pool =
  [| uncommon1; uncommon2; uncommon3; uncommon4; uncommon5; uncommon6 |]

let rare_pool = [| rare1; rare2; rare3; rare4; rare5 |]

let ordered_cards =
  [|
    common1;
    common2;
    common3;
    common4;
    common5;
    common6;
    common7;
    uncommon1;
    uncommon2;
    uncommon3;
    uncommon4;
    uncommon5;
    uncommon6;
    rare1;
    rare2;
    rare3;
    rare4;
    rare5;
  |]

let generate_from_id id_num =
  let array_num = id_num - 1 in
  if array_num >= Array.length ordered_cards || array_num < 0 then
    failwith "Invalid card ID"
  else ordered_cards.(id_num - 1)

let generate_from_pool seed pool =
  let index = Random.State.int seed (Array.length pool) in
  pool.(index)

(** takes in a card rarity (common, uncommon, rare) and generates a
    corresponding card*)
let generate_card rarity seed =
  match rarity with
  | Common -> generate_from_pool seed common_pool
  | Uncommon -> generate_from_pool seed uncommon_pool
  | Rare -> generate_from_pool seed rare_pool

let randomize_rarity seed =
  let chance = Random.State.int seed 100 in
  if chance < 25 then Rare
  else if chance >= 25 && chance < 75 then Uncommon
  else Common

let get_card_name card = card.name
let get_card_effect card = card.effects
let get_card_energy card = card.energy
let get_card_id card = card.id

let keyword_to_string word =
  match word with
  | Attack -> "Attack"
  | Defend -> "Defend"
  | Heal -> "Heal"
  | Draw -> "Draw"
  | Buff -> "Buff"
  | Debuff Poison -> "Poison"
  | Debuff Weaken -> "Weaken"

let get_card_effect_string card =
  let effect_list = get_card_effect card in
  List.map
    (fun (word, num) ->
      String.concat " " [ keyword_to_string word; string_of_float num ])
    effect_list
