type item =
  | Cards of Cards.t
  | Goods of Goods.t

type slot = {
  item : item;
  price : int;
  mutable count : int;
}

type transaction_result =
  | Complete
  | Empty_slot
  | Not_enough_gold
  | Not_enough_good
  | Not_sellable
  | Invalid_action
  | No_previous_page
  | No_next_page

type selection = slot option array

type shop_state =
  | Buying
  | Selling
  | Leaving

(** [sell_rate] is the fraction of a good's price paid by the shop. *)
let sell_rate = 0.8

(** [sell_price good] is the amount paid for one [good], rounded down and capped
    at its final score value. *)
let sell_price good =
  let rate_price =
    int_of_float (float_of_int (Goods.price good) *. sell_rate)
  in
  min rate_price (Goods.score good)

type t = {
  buy_menu : selection;
  mutable sell_menu : selection array;
  player : Player.t;
  mutable page_num : int;
  mutable status : shop_state;
  mutable selected : int option;
}

let randomize_price price seed =
  let modifier = Random.State.int seed 41 in
  let mod_price = (price * 100) + (price * (modifier - 10)) in
  mod_price / 100

let slot_init slot_item cost num =
  Some { item = slot_item; price = cost; count = num }

let base_common_price = 30
let base_uncommon_price = 50
let base_rare_price = 100

let create_card_slot rarity seed =
  match rarity with
  | Cards.Common ->
      let common_card = Cards.(generate_card rarity seed) in
      let card_price = randomize_price base_common_price seed in
      slot_init (Cards common_card) card_price 1
  | Cards.Uncommon ->
      let uncommon_card = Cards.(generate_card rarity seed) in
      let card_price = randomize_price base_uncommon_price seed in
      slot_init (Cards uncommon_card) card_price 1
  | Cards.Rare ->
      let rare_card = Cards.(generate_card rarity seed) in
      let card_price = randomize_price base_rare_price seed in
      slot_init (Cards rare_card) card_price 1

let group_array array group_size =
  Array.init
    ((Array.length array + group_size - 1) / group_size)
    (fun i ->
      Array.init group_size (fun j ->
          let index = (i * group_size) + j in
          if index < Array.length array then array.(index) else None))

(** Refreshes the selling menu using the player's current goods. *)
let refresh_sell_menu shop =
  let player_goods = Player.get_goods shop.player in
  let sell_array =
    Array.map
      (fun (good, num) -> slot_init (Goods good) (sell_price good) num)
      player_goods
  in
  let pages = group_array sell_array 6 in
  shop.sell_menu <-
    (if Array.length pages = 0 then [| Array.make 6 None |] else pages);
  shop.page_num <- 0

(** Takes in rng seed to generate shop. *)
let init_shop seed player_data =
  let card_slot1 = create_card_slot Cards.Common seed in
  let card_slot2 = create_card_slot Cards.Uncommon seed in
  let card_slot3 = create_card_slot (Cards.randomize_rarity seed) seed in

  let buy_goods_list = Goods.random_selection seed 3 in

  let convert_goods =
    List.map
      (fun good ->
        slot_init (Goods good) (randomize_price (Goods.price good) seed) 99)
      buy_goods_list
  in

  let buy_list = [ card_slot1; card_slot2; card_slot3 ] @ convert_goods in
  let buy_array = Array.of_list buy_list in

  let player_goods = Player.get_goods player_data in
  let sell_array =
    Array.map
      (fun (good, num) -> slot_init (Goods good) (sell_price good) num)
      player_goods
  in

  let pages = group_array sell_array 6 in
  let paged_sell =
    if Array.length pages = 0 then [| Array.make 6 None |] else pages
  in

  {
    buy_menu = buy_array;
    sell_menu = paged_sell;
    player = player_data;
    page_num = 0;
    status = Buying;
    selected = None;
  }

let get_buy_menu shop = shop.buy_menu
let get_page_num shop = shop.page_num
let get_whole_sell_menu shop = shop.sell_menu
let get_current_sell_menu shop = shop.sell_menu.(get_page_num shop)
let get_status shop = shop.status
let get_selected shop = shop.selected

let get_current_menu shop =
  match get_status shop with
  | Buying -> get_buy_menu shop
  | Selling -> get_current_sell_menu shop
  | Leaving -> invalid_arg "Leaving shop"

let get_price shop index =
  let current_menu = get_current_menu shop in
  if index < 0 || index >= Array.length current_menu then
    invalid_arg "Index is out of bounds"
  else
    match current_menu.(index) with
    | Some slot -> Some slot.price
    | None -> None

let get_item_name shop index =
  let current_menu = get_current_menu shop in
  if index < 0 || index >= Array.length current_menu then
    invalid_arg "Index is out of bounds"
  else
    match current_menu.(index) with
    | Some slot -> (
        match slot.item with
        | Cards card -> Cards.get_card_name card
        | Goods good -> Goods.name good)
    | None -> "EMPTY"

let get_menu_data shop =
  let current_menu = get_current_menu shop |> Array.to_list in
  current_menu
  |> List.map (function
    | None -> ("EMPTY", "N/A", 0, 0, None)
    | Some slot -> (
        match slot.item with
        | Cards card ->
            ( Cards.get_card_name card,
              "Card",
              slot.count,
              slot.price,
              Some
                ( Cards.get_card_energy card,
                  List.map
                    (fun (keyword, amount) ->
                      Printf.sprintf "%s: %g"
                        (match keyword with
                        | Cards.Attack -> "Attack"
                        | Cards.Defend -> "Defend"
                        | Cards.Heal -> "Heal"
                        | Cards.Draw -> "Draw"
                        | Cards.Buff -> "Buff"
                        | Cards.Debuff _ -> "Debuff")
                        amount)
                    (Cards.get_card_effect card) ) )
        | Goods good ->
            ( Goods.name good,
              "Good",
              slot.count,
              slot.price,
              Some (Goods.score good, Goods.effects good) )))

let remove_item shop index =
  let current_menu = get_current_menu shop in
  if index < 0 || index >= Array.length current_menu then
    invalid_arg "Index is out of bounds"
  else current_menu.(index) <- None

(** Takes in index of item and shop and returns the transaction result. *)
let transaction shop index count =
  let current_menu = get_current_menu shop in
  if index < 0 || index >= Array.length current_menu then
    invalid_arg "Index is out of bounds"
  else
    let curr_slot = current_menu.(index) in
    match curr_slot with
    | None -> Empty_slot
    | Some chosen_slot -> (
        let item_type = chosen_slot.item in
        let cost = chosen_slot.price * count in
        let player = shop.player in
        let funds = Player.get_gold player in
        let state = get_status shop in
        let supply = chosen_slot.count in

        match state with
        | Buying -> (
            if cost > funds then Not_enough_gold
            else
              match item_type with
              | Cards card -> (
                  match Player.add_card card player with
                  | Error _ -> Invalid_action
                  | Ok () ->
                      ignore (Player.add_gold (-cost) player);
                      remove_item shop index;
                      Complete)
              | Goods good -> (
                  if count > supply then Not_enough_good
                  else
                    match Player.add_good good count player with
                    | Error _ -> Invalid_action
                    | Ok () ->
                        ignore (Player.add_gold (-cost) player);
                        chosen_slot.count <- supply - count;
                        Complete))
        | Selling -> (
            match item_type with
            | Cards _ -> Not_sellable
            | Goods good -> (
                if count > supply then Not_enough_good
                else
                  match Player.remove_good_amount good count player with
                  | Error _ -> Not_enough_good
                  | Ok () -> (
                      match Player.add_gold cost player with
                      | Error e -> failwith ("shop sell error: " ^ e)
                      | Ok () ->
                          chosen_slot.count <- supply - count;
                          if chosen_slot.count = 0 then remove_item shop index;
                          Complete)))
        | Leaving -> Invalid_action)

(** Runs a transaction and clears the selection if it succeeds. *)
let run_transaction shop_instance selected_index count =
  let outcome = transaction shop_instance (selected_index - 1) count in
  if outcome = Complete then shop_instance.selected <- None;
  (shop_instance, outcome)

let run_shop shop_instance input_option =
  match input_option with
  | None -> (shop_instance, Invalid_action)
  | Some input -> (
      match get_selected shop_instance with
      | None ->
          if input >= 1 && input <= 6 then (
            shop_instance.selected <- input_option;
            (shop_instance, Complete))
          else if input = 7 then (
            shop_instance.selected <- None;
            match shop_instance.status with
            | Buying ->
                shop_instance.status <- Selling;
                refresh_sell_menu shop_instance;
                (shop_instance, Complete)
            | Selling ->
                shop_instance.status <- Buying;
                shop_instance.page_num <- 0;
                (shop_instance, Complete)
            | Leaving -> (shop_instance, Invalid_action))
          else if input = 8 then
            let page = get_page_num shop_instance in
            if page > 0 then (
              shop_instance.page_num <- page - 1;
              (shop_instance, Complete))
            else (shop_instance, No_previous_page)
          else if input = 9 then
            let page = get_page_num shop_instance in
            if page < Array.length (get_whole_sell_menu shop_instance) - 1 then (
              shop_instance.page_num <- page + 1;
              (shop_instance, Complete))
            else (shop_instance, No_next_page)
          else if input = 0 then (
            shop_instance.status <- Leaving;
            (shop_instance, Complete))
          else (shop_instance, Invalid_action)
      | Some select -> (
          let chosen_slot = (get_current_menu shop_instance).(select - 1) in
          match chosen_slot with
          | None ->
              shop_instance.selected <- None;
              (shop_instance, Empty_slot)
          | Some slot_data -> (
              match slot_data.item with
              | Cards _ ->
                  if input = 1 then run_transaction shop_instance select 1
                  else if input = 0 then (
                    shop_instance.selected <- None;
                    (shop_instance, Complete))
                  else (shop_instance, Invalid_action)
              | Goods _ ->
                  if input = 1 then run_transaction shop_instance select 1
                  else if input = 2 then run_transaction shop_instance select 5
                  else if input = 3 then run_transaction shop_instance select 10
                  else if input = 4 then run_transaction shop_instance select 25
                  else if input = 5 then run_transaction shop_instance select 50
                  else if input = 6 then
                    run_transaction shop_instance select 100
                  else if input = 0 then (
                    shop_instance.selected <- None;
                    (shop_instance, Complete))
                  else (shop_instance, Invalid_action))))
