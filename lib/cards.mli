type debuff =
  | Poison
  | Weaken

type keyword =
  | Attack
  | Defend
  | Heal
  | Draw
  | Buff
  | Debuff of debuff  (** Keywords to determine effects of a card*)

type rarity =
  | Common
  | Uncommon
  | Rare  (** Type for different card categories *)

type t
(** Cards type, record of card name, card energy, and keywords+modifier
    ((keyword * float) list, and an int id. Paired int either represents a
    multiplier or the flat effects depending on the keyword)*)

val generate_from_id : int -> t
(** [generate_card] takes in an int and returns the corresponding card if it
    exists and throws an error if it is out of bounds*)

val generate_card : rarity -> Random.State.t -> t
(** [generate_card] takes in a card rarity (common, uncommon, rare) and rng seed
    and generates a corresponding card from their corresponding pools*)

val randomize_rarity : Random.State.t -> rarity
(** [randomize_rarity] takes in an rng seed and outputs Common 25% of the time,
    Uncommon 50% of the time, and Rare 25% of the time.*)

val get_card_name : t -> string
(** [get_card_name] takes in the card type and returns its string name*)

val get_card_effect : t -> (keyword * float) list
(** [get_card_name] takes in the card type and returns a list of keyword and int
    tuples.*)

val get_card_energy : t -> int
(** [get_card_energy] takes in the card type and returns the energy cost.*)

val get_card_id : t -> int
(** [get_card_id] takes in the card type and returns its associated id number.*)

val get_card_effect_string : t -> string list
(** [get_card_effect_string] takes in a card and returns the effect list as a
    list of strings*)
