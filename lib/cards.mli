
type keyword =
| Attack
| Defend
| Heal
| Draw
| Buff
(** Keywords to determine effects of object*)

type rarity =
| Common
| Uncommon
| Rare
(** Type for different card pools *)

type t
(** Cards type, record of card name, card energy, and keywords+modifier 
((keyword * int) list. Paired int either represents a multiplier or the flat effects
depending on the keyword)*)


val generate_card : rarity -> Random.State.t -> t
(** [generate_card] takes in a card rarity (common, uncommon, rare) and rng seed and generates a
    corresponding card from their corresponding pools*)

val make_card : string -> int -> (keyword * int) list -> t
(** [make_card name energy effects] is a card called [name] that costs
    [energy] and has [effects], in order. Use it to build a specific card for
    tests, e.g. [make_card "Quick Study" 0 [ (Draw, 2) ]]. *)

val get_card_name : t -> string
(** [get_card_name] takes in the card type and returns its string name*)

val get_card_effect : t -> (keyword * int) list
(** [get_card_effect] takes in the card type and returns a list of keyword and int tuples.*)

val get_card_energy : t -> int
(** [get_card_energy] takes in the card type and returns the energy cost.*)
