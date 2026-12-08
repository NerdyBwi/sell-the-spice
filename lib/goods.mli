(** Goods are trade items (spices) that the player buys in shops and holds in
    their inventory. Goods count towards the final score, while also sometimes
    providing flat attack, hp, or energy bonuses.

    A value of type [t] is one {e kind} of good (for example: Saffron), not a
    single item. Quantities are tracked by [Player]. Two goods are equal under
    [=] exactly when they are the same kind. *)

type t
(** One kind of good. Abstract, but safe to compare with [=]. *)

type rarity =
  | Common
  | Uncommon
  | Rare
      (** How rare a good is. Rarer goods are meant to appear less often in
          shops. *)

val name : t -> string
(** [name g] is the display name of [g], e.g. ["Saffron"]. Names are unique
    across [all]. *)

val description : t -> string
(** [description g] is a short flavor text for [g], shown in shops. *)

val price : t -> int
(** [price g] is the gold cost to buy one [g] in a shop. Always positive. *)

val score : t -> int
(** [score g] is how many points one [g] adds to the final score. Never
    negative. *)

val all : t list
(** [all] is every good in the game, cheapest first, with no duplicates. *)

val of_name : string -> t option
(** [of_name s] is [Some g] if the good [g] in [all] has name [s] (exact,
    case-sensitive match), and [None] otherwise. *)

val random_selection : Random.State.t -> int -> t list
(** [random_selection rng n] is [min n (List.length all)] distinct goods chosen
    at random from [all] using [rng], for a shop to offer. The first two are
    [Common]; each one after that is [Uncommon] with 80% chance and [Rare] with
    20% chance. When no goods of the wanted rarity are left, one of another
    rarity is used instead. Two states created from the same seed give the same
    result. Raises [Invalid_argument] if [n < 0]. *)

val inventory_score : (t * int) array -> int
(** [inventory_score inv] is the sum of [score g * count] over every
    [(g, count)] in [inv]; [0] for an empty array. Takes the shape that
    [Player.get_goods] returns. *)

val to_string : t -> string
(** [to_string g] is a one-line summary of [g] for menus, giving its name, price
    and description, e.g.
    ["Clove (25 gold): Tiny dried buds with a sharp bite."]. *)

val atk_bonus : t -> int
(** [atk_bonus g] is the attack one [g] adds while held. Never negative. *)

val hp_bonus : t -> int
(** [hp_bonus g] is the max HP one [g] adds while held. Never negative. *)

val energy_bonus : t -> int
(** [energy_bonus g] is the extra energy per combat turn that holding [g] gives.
    Never negative. Unlike the other bonuses it does not stack: see
    [inventory_energy]. *)

val rarity : t -> rarity
(** [rarity g] is how rare [g] is. *)

val inventory_bonuses : (t * int) array -> int * int
(** [inventory_bonuses inv] is [(atk, hp)], where [atk] is the sum of
    [atk_bonus g * count] and [hp] the sum of [hp_bonus g * count] over every
    [(g, count)] in [inv]; [(0, 0)] for an empty array. Takes the shape that
    [Player.get_goods] returns. *)

val inventory_energy : (t * int) array -> int
(** [inventory_energy inv] is the largest [energy_bonus g] over every
    [(g, count)] in [inv] with [count > 0], or [0] if there is none. It is the
    largest, not the sum, so holding several energy goods gives no more than
    holding the best one. Takes the shape that [Player.get_goods] returns. *)

val effects : t -> string list
(** [effects g] describes each bonus [g] gives while held, attack first, then
    max HP, then energy, leaving out bonuses that are zero; [[]] for a good with
    no bonuses. For example, a good with +2 attack and +15 max HP gives
    [["+2 ATK"; "+15 Max HP"]], and a good with +1 energy gives
    [["+1 Energy per turn (doesn't stack)"]]. *)
