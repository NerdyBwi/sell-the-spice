type rarity =
  | Common
  | Uncommon
  | Rare

(* AF: [{ name; description; price; score }] is the kind of good called [name],
   costing [price] gold to buy and adding [score] points to the final score. RI:
   [name] is non-empty, [price > 0], [score >= 0]. No two goods in [all] share a
   [name]. *)
type t = {
  name : string;
  description : string;
  price : int;
  score : int;
  atk_bonus : int;
  hp_bonus : int;
  energy_bonus : int;
  rarity : rarity;
}

let name g = g.name
let description g = g.description
let price g = g.price
let score g = g.score
let atk_bonus g = g.atk_bonus
let hp_bonus g = g.hp_bonus
let energy_bonus g = g.energy_bonus
let rarity g = g.rarity

(* ---------- Catalog, cheapest first ---------- *)

let salt =
  {
    name = "Salt";
    description = "Cheap and everywhere, but it adds up.";
    price = 4;
    score = 7;
    atk_bonus = 0;
    hp_bonus = 0;
    energy_bonus = 0;
    rarity = Common;
  }

let pepper =
  {
    name = "Black Pepper";
    description = "A sailor's staple. Sells steadily.";
    price = 8;
    score = 14;
    atk_bonus = 0;
    hp_bonus = 0;
    energy_bonus = 0;
    rarity = Common;
  }

let turmeric =
  {
    name = "Turmeric";
    description = "Golden powder that stains everything.";
    price = 15;
    score = 21;
    atk_bonus = 0;
    hp_bonus = 0;
    energy_bonus = 0;
    rarity = Common;
  }

let cinnamon =
  {
    name = "Cinnamon";
    description = "Curled bark with a sweet, warm smell.";
    price = 20;
    score = 20;
    atk_bonus = 0;
    hp_bonus = 5;
    energy_bonus = 0;
    rarity = Common;
  }

let nutmeg =
  {
    name = "Nutmeg";
    description = "Once worth more than its weight in gold.";
    price = 30;
    score = 12;
    atk_bonus = 1;
    hp_bonus = 0;
    energy_bonus = 0;
    rarity = Uncommon;
  }

let cardamom =
  {
    name = "Cardamom";
    description = "Green pods prized by every merchant.";
    price = 20;
    score = 16;
    atk_bonus = 0;
    hp_bonus = 15;
    energy_bonus = 0;
    rarity = Uncommon;
  }

let clove =
  {
    name = "Clove";
    description = "Tiny dried buds with a sharp bite.";
    price = 25;
    score = 42;
    atk_bonus = 0;
    hp_bonus = 0;
    energy_bonus = 0;
    rarity = Uncommon;
  }

let star_anise =
  {
    name = "Star Anise";
    description = "Pretty to look at. Buyers are fickle.";
    price = 45;
    score = 30;
    atk_bonus = 1;
    hp_bonus = 5;
    energy_bonus = 0;
    rarity = Uncommon;
  }

let vanilla =
  {
    name = "Vanilla";
    description = "Slow to grow and hard to come by.";
    price = 40;
    score = 80;
    atk_bonus = 0;
    hp_bonus = 0;
    energy_bonus = 0;
    rarity = Rare;
  }

let saffron =
  {
    name = "Saffron";
    description = "Red threads picked by hand. Said to steady a fighter's hand.";
    price = 80;
    score = 40;
    atk_bonus = 2;
    hp_bonus = 15;
    energy_bonus = 0;
    rarity = Rare;
  }

let spice =
  {
    name = "Spice";
    description =
      "The legendary blend. Every merchant wants it; few have seen it.";
    price = 125;
    score = 100;
    atk_bonus = 0;
    hp_bonus = 25;
    energy_bonus = 1;
    rarity = Rare;
  }

let all =
  [
    salt;
    pepper;
    turmeric;
    cinnamon;
    nutmeg;
    cardamom;
    clove;
    star_anise;
    vanilla;
    saffron;
    spice;
  ]

(* ---------- Operations ---------- *)

let of_name s = List.find_opt (fun g -> g.name = s) all

(* [pool rng r] is every good in [all] with rarity [r], in random order. *)
let pool rng r =
  let goods = Array.of_list (List.filter (fun g -> g.rarity = r) all) in
  Array.shuffle ~rand:(Random.State.int rng) goods;
  Array.to_list goods

let random_selection rng n =
  if n < 0 then invalid_arg "Goods.random_selection: negative count"
  else
    let pools =
      [
        (Common, ref (pool rng Common));
        (Uncommon, ref (pool rng Uncommon));
        (Rare, ref (pool rng Rare));
      ]
    in
    (* [take r] removes and returns the next good in pool [r], if any. *)
    let take r =
      let p = List.assoc r pools in
      match !p with
      | [] -> None
      | g :: rest ->
          p := rest;
          Some g
    in
    let slot_rarity i =
      if i < 2 then Common
      else if Random.State.int rng 100 < 80 then Uncommon
      else Rare
    in
    let count = min n (List.length all) in
    let rec fill i =
      if i >= count then []
      else
        let g =
          match
            List.find_map take [ slot_rarity i; Uncommon; Rare; Common ]
          with
          | Some g -> g
          | None -> assert false (* impossible: count <= List.length all *)
        in
        g :: fill (i + 1)
    in
    fill 0

let inventory_score inv =
  Array.fold_left (fun total (g, count) -> total + (g.score * count)) 0 inv

let inventory_bonuses inv =
  Array.fold_left
    (fun (atk, hp) (g, count) ->
      (atk + (g.atk_bonus * count), hp + (g.hp_bonus * count)))
    (0, 0) inv

let inventory_energy inv =
  Array.fold_left
    (fun best (g, count) -> if count > 0 then max best g.energy_bonus else best)
    0 inv

let to_string g = Printf.sprintf "%s (%d gold): %s" g.name g.price g.description

let effects g =
  List.filter_map
    (fun (amount, label) ->
      if amount > 0 then Some (Printf.sprintf "+%d %s" amount label) else None)
    [
      (g.atk_bonus, "ATK");
      (g.hp_bonus, "Max HP");
      (g.energy_bonus, "Energy per turn (doesn't stack)");
    ]
