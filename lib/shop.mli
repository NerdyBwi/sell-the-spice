type t
(** Shop type, is a record of the buying menu (cards and goods available for
    sale at the shop), the selling menu (goods the player has in their
    inventory), the current page number of the selling menu (if the player holds
    more than 6 goods), and the current mode of the shop *)

type item
(** Variant of cards/goods/anything else in shop*)

type slot
(** Record of an item and its associated price and count in the shop*)

type selection
(** An array of slot options that represents the available goods in a given menu*)

type transaction_result =
  | Complete
  | Empty_slot
  | Not_enough_gold
  | Not_enough_good
  | Not_sellable
  | Invalid_action
  | No_previous_page
  | No_next_page  (** Variant for outcomes of a transaction request*)

type shop_state =
  | Buying
  | Selling
  | Leaving  (** Variant for determining the available actions at the shop*)

val init_shop : Random.State.t -> Player.t -> t
(** [init_shop] takes in rng seed to generate shop *)

val get_buy_menu : t -> selection
(** [get_buy_menu] takes in shop and returns the selection of goods available
    for purchase*)

val get_whole_sell_menu : t -> selection array
(** [get_whole_sell_menu] takes in shop and returns the entire inventory of
    goods that the player can sell, sorted into pages of 6 slots per page*)

val get_current_sell_menu : t -> selection
(** [get_current_sell_menu] takes in the shop and returns the current page of
    goods that the player can see in the shop*)

val get_status : t -> shop_state
(** [get_status] takes in a shop and returns the mode of the shop*)

val get_selected : t -> int option
(** [get_selected] takes in a shop and returns the current selected slot index
    (used for enabling bulk purchases of goods and purchase confirmations)*)

val get_current_menu : t -> selection
(** [get_current_menu] takes in a shop and determines the current selection of
    slots on display in the shop*)

val get_price : t -> int -> int option
(** [get_price] takes in a shop and the index of a slot in the current menu in
    the shop and returns its associated price if it has an item and None if its
    doesnt*)

val get_item_name : t -> int -> string
(** [get_item_name] takes in a shop and the index of a slot in the current menu
    in the shop and returns its associated name if it has an item and "EMPTY" if
    its doesnt*)

val get_menu_data :
  t -> (string * string * int * int * (int * string list) option) list
(** Takes in a shop object and return a list of tuples containing the names,
    good type, buy/sell information of everything in the shop. The last field is
    [Some (energy, effects)] for a card, e.g.
    [Some (1, ["Attack 2.0"; "Defend 2.0"])] for a card that costs 1 energy and
    attacks for 2.0 modifer and defends for 2.0 modifier, and
    [Some (score, effects)] for a good, its [Goods.value] and [Goods.effects],
    e.g. [Some (24, ["+2 ATK"; "+15 Max HP"])] for a good with score 24, +2
    attack and +15 max HP. It is [None] for empty slots. *)

val transaction : t -> int -> int -> transaction_result
(** [transaction] takes in a shop, the index in the current menu of the item the
    transaction wants to interact with, and the count of the transaction, and
    outputs the result of executing the transaction (the type of transaction
    being determined by the current state of the shop)*)

val run_shop : t -> int option -> t * transaction_result
(** [run_shop] takes in a shop and input to perform a transaction based on the
    shop's current selected index (if it has one), status, and input number, and
    returns the shop after the attempted transaction and the result of that
    transaction

    Controls for reference:

    If there is no currently selected index:
    {v
    1-6 : sets the selected index to the number inputted
    7: Changes the mode of the shop from buying to selling or vice versa
    8: Moves the shop back a page in the sell menu (if one exists)
    9: Moves the shop forward a page in the sell menu (if one exists)
    0: Exits the shop
    v}

    If there is a selected index: (For cards)
    {v
    1: Confirms purchase
    0: Cancels transaction
    v}
    For goods (buys/sell count):
    {v
    1: 1x | 2: 5x | 3: 10x | 4: 25x | 5: 50x | 6: 100x
    0: Cancels transaction
    v}*)
