(** Holds the enemy representation and the methods for creating and modifying
    them. *)

type action =
  (* We can decide to add on more actions *)
  | Attack of int
  | Defend of int
  | Pass
      (** [action] represents the intended move an enemy will perform on its
          turn. *)

type t = {
  name : string;
  mutable hp : int;
  max_hp : int;
  mutable atk : float;
  def : float;
      (* this value represents how much an enemy typically defends by. *)
  mutable block : int;
  mutable poison : int;
  mutable weaken : int;
  gold_drop : int;
  mutable intent : action;
}
(**Contains data representing a single enemy.*)

(* ============================================================================
   Construction functions
   ============================================================================ *)

(* Constants that represent how fast an enemy scales off of round number. *)
let fast_s = 0.15
let medium_s = 0.05
let slow_s = 0.025

(**Contains the pool of enemies. Entry [0] corresponds to common enemies, Entry
   [1] corresponds to "elite" enemies, Entry [2] corresponds to "boss" enemies.

   Each entry's enemy is in the form of:
   [(name, [hp; atk; def; gold_drop], scale_factor, count)])*)
let enemy_pool =
  [|
    [|
      ("Ghoul", [ 50.; 5.; 5.; 100. ], fast_s, 1);
      ("Bandit", [ 85.; 10.; 2.; 120. ], fast_s, 1);
      ("Angry Beggar", [ 50.; 5.; 0.; 70. ], fast_s, 2);
      ("Sentient Cactus", [ 100.; 2.; 10.; 100. ], fast_s, 1);
    |];
    [|
      ("Grave Robber", [ 250.; 15.; 10.; 250. ], fast_s, 1);
      ("Pack Bandit", [ 85.; 10.; 2.; 120. ], fast_s, 3);
    |];
    [|
      ("Raider Lord", [ 600.; 20.; 10.; 1000. ], medium_s, 1);
      ("The Great Sand Pit", [ 1000.; 5.; 10.; 1000. ], slow_s, 1);
      ("Grave Pilferer", [ 200.; 8.; 10.; 500. ], medium_s, 3);
    |];
    (* joke enemies not intended to be accessible from the final game *)
    [|
      ("sandbag", [ 5000.; 0.; 0.; 0. ], 0., 1);
      ("jim", [ 67420.; 67420.; 67420.; 999. ], slow_s, 1);
      ("jimender", [ 67421.; 67421.; 67421.; 10000. ], medium_s, 1);
    |];
  |]

(** [make_enemy name hp atk def gold_drop] creates a custom enemy with [name],
    starting [hp], base [atk], base [def], and a base [gold_drop] for
    deterministic testing. *)
let make_enemy name hp atk def gold_drop =
  {
    name;
    hp;
    max_hp = hp;
    atk = float_of_int atk;
    def = float_of_int def;
    block = 0;
    poison = 0;
    weaken = 0;
    gold_drop;
    intent = Pass;
  }

(**[pull_enemy] is a helper function that pulls the enemy stats out of the enemy
   pool given the index values.*)
let pull_enemy i j round =
  let name, stats, scale, count = enemy_pool.(i).(j) in
  let round_f = float_of_int round in
  let helper_tup_of_lst lst =
    (* extracts the stats out of the list part of the enemy data *)
    match lst with
    | [ hp; atk; def; gd ] -> (hp, atk, def, gd)
    | _ -> failwith ("Malformed enemy data error for: " ^ name)
  in
  let hp, atk, def, gd =
    stats
    |> List.map (fun x -> x *. (1. +. (scale *. round_f)))
    |> helper_tup_of_lst
  in
  (name, int_of_float hp, atk, def, int_of_float gd, count)

(**[_pull_enemy i j] immediately constructs an enemy from the matrix value
   located at ([i], [j]) inside the enemy pool with a scaling based on round 0.
*)
let _pull_enemy i j =
  let name, hp, atk, def, gold_drop, _ = pull_enemy i j 0 in
  make_enemy name hp (int_of_float atk) (int_of_float def) gold_drop

(** [init_enemies rng round] chooses one kind of enemy randomly using [rng] and
    initializes its stats scaled by [round]. *)
let init_enemies rng round =
  let randval = Random.State.int_in_range rng ~min:1 ~max:100 in
  (* default randomness bound: 1-80 = common enemy, 81-100 *)
  let difficulty = if randval <= 80 then 0 else 1 in
  (* randomness isn't implemented yet, so it currently just pulls the ghoul from
     the pool. *)
  let diff_pool = enemy_pool.(difficulty) in
  let randval =
    Random.State.int_in_range rng ~min:0 ~max:(Array.length diff_pool - 1)
  in
  let name, hp, atk, def, gd, count = pull_enemy difficulty randval round in
  let rec helper_init_enemy acc count =
    if count > 0 then
      helper_init_enemy
        (make_enemy name hp (int_of_float atk) (int_of_float def) gd :: acc)
        (count - 1)
    else acc
  in
  helper_init_enemy [] count

(** [init_enemies rng round] chooses one kind of enemy randomly using [rng] and
    initializes its stats scaled by [round]. *)
let init_boss rng round =
  (* it's a bossu bro *)
  let diff_pool = enemy_pool.(2) in
  let randval =
    Random.State.int_in_range rng ~min:0 ~max:(Array.length diff_pool - 1)
  in
  let name, hp, atk, def, gd, count = pull_enemy 2 randval round in
  let rec helper_init_enemy acc count =
    if count > 0 then
      helper_init_enemy
        (make_enemy name hp (int_of_float atk) (int_of_float def) gd :: acc)
        (count - 1)
    else acc
  in
  helper_init_enemy [] count

(* ============================================================================
   State functions
   ============================================================================ *)

(** [get_name enemy] is the display name of [enemy]. *)
let get_name e = e.name

(** [get_hp enemy] is the current health points of [enemy]. *)
let get_hp e = e.hp

(** [get_max_hp enemy] is the maximum health points of [enemy]. *)
let get_max_hp e = e.max_hp

(** [get_atk enemy] is the current attack stat of [enemy]. *)
let get_atk e = int_of_float e.atk

(** [get_block enemy] is the current temporary block/defense of [enemy]. *)
let get_block e = e.block

(** [check_alive enemy] is [true] if [enemy] has positive HP *)
let check_alive e = e.hp > 0

(** [add_hp delta enemy] adds [delta] (positive for healing, negative for
    damage) to [enemy]'s HP. Returns [Error msg] if [enemy] is not alive. *)
let add_hp d e =
  if check_alive e then Ok (e.hp <- min (e.hp + d) e.max_hp)
  else
    Error
      (Printf.sprintf
         "Attempted to add [%d] to [HP: %d]; failed due to enemy not being \
          alive."
         d e.hp)

(** [add_atk delta enemy] modifies [enemy]'s attack stat by [delta]. *)
let add_atk d e =
  let outcome = e.atk +. float_of_int d in
  if outcome >= 0. then Ok (e.atk <- outcome)
  else
    Error
      (Printf.sprintf
         "Attempted to add [%d] to [Atk: %f]; failed due to negative atk \
          outcome."
         d e.atk)

(** [set_block amount enemy] sets [enemy]'s temporary block to [amount]. *)
let set_block a e = e.block <- a

let get_poison e = e.poison
let get_weaken e = e.weaken

let add_debuff debuff amount e =
  if amount > 0 then
    match debuff with
    | Cards.Poison -> e.poison <- e.poison + amount
    | Cards.Weaken -> e.weaken <- e.weaken + amount

let tick_debuffs e =
  e.poison <- max 0 (e.poison - 1);
  e.weaken <- max 0 (e.weaken - 1)

(* ============================================================================
   Combat functions
   ============================================================================ *)

(** [get_intent enemy] is the action [enemy] currently plans to take at the end
    of the turn. *)
let get_intent e = e.intent

(** [choose_next_intent rng enemy] selects, updates, and returns the next
    planned [action] for [enemy] using [rng]. *)
let choose_next_intent rng e =
  let roll = Random.State.int rng 10 in
  let next_intent =
    if roll < 6 then Attack (int_of_float e.atk)
    else if roll < 9 then Defend (int_of_float e.def)
    else Pass
  in
  e.intent <- next_intent;
  next_intent

(** [intent_to_string enemy] is a human-readable description of [enemy]'s
    current planned action (e.g., ["Will deal 12 damage"]). *)
let intent_to_string e =
  let i = get_intent e in
  match i with
  | Attack v -> Printf.sprintf "Attack %d" v
  | Defend v -> Printf.sprintf "Block %d" v
  | Pass -> "Pass"

(** [scale_turn turn enemy] scales [enemy]'s stats (such as attack damage) based
    on the current combat [turn] number. *)
let scale_turn turn e =
  if turn > 1 then e.atk <- max (e.atk *. (1. +. medium_s)) (e.atk +. 1.)

(** [get_gold_drop rng enemy] is the amount of gold dropped when [enemy] is
    defeated. *)
let get_gold_drop rng e =
  if e.gold_drop <= 0 then 0
  else
    let spread = max 1 (e.gold_drop / 4) in
    let offset = Random.State.int rng ((2 * spread) + 1) - spread in
    max 1 (e.gold_drop + offset)
