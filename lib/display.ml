(** [print_banner ()] displays the game's title. *)
let print_banner () =
  print_endline "================================";
  print_endline "         SELL THE SPICE";
  print_endline "================================";
  print_endline "\nWelcome to Sell the Spice!"

(** [print_section title] displays a section heading. *)
let print_section title = Printf.printf "\n========== %s ==========\n" title

(** [print_stage stage total] displays the current stage. *)
let print_stage stage total =
  Printf.printf "\n========== STAGE %d / %d ==========\n" stage total

(** [print_player_stats player goods_value] displays player statistics. *)
let print_player_stats player goods_value =
  Printf.printf "\nMerchant: %s\n" (Player.get_name player);
  Printf.printf "Health: %d/%d\n" (Player.get_hp player)
    (Player.get_max_hp player);
  Printf.printf "Damage: %d\n" (Player.get_atk player);
  Printf.printf "Gold: %d\n" (Player.get_gold player);
  Printf.printf "Goods value: %d\n" goods_value

(** [print_enemy enemy] displays the enemy's health, block, and intent. *)
let print_enemy enemy =
  Printf.printf "\nEnemy: %s\n" (Enemies.get_name enemy);
  Printf.printf "Health: %d/%d | Block: %d\n" (Enemies.get_hp enemy)
    (Enemies.get_max_hp enemy) (Enemies.get_block enemy);
  Printf.printf "Intent: %s\n" (Enemies.intent_to_string enemy)

(** [print_enemy_defeated enemy] displays a message when an enemy is defeated.
*)
let print_enemy_defeated enemy =
  Printf.printf "\n%s has been defeated! (0 HP)\n" (Enemies.get_name enemy)

(** [string_of_keyword keyword] returns a readable name for a card keyword. *)
let string_of_keyword = function
  | Cards.Attack -> "Attack"
  | Cards.Defend -> "Defend"
  | Cards.Heal -> "Heal"
  | Cards.Draw -> "Draw"
  | Cards.Buff -> "Buff"
  | Cards.Debuff _ -> "Debuff"

(** [print_card index card] displays a card's index, name, cost, and effect. *)
let print_card index card =
  let effects = Cards.get_card_effect card in
  match effects with
  | [] -> failwith "Card has no effects"
  | (keyword, amount) :: _ ->
      Printf.printf "%d. %s (Cost: %d) - %s %g\n" index
        (Cards.get_card_name card)
        (Cards.get_card_energy card)
        (string_of_keyword keyword)
        amount

(** [construct_hand_string cards] creates a string that represents the cards
    held by the player. An example is provided in a comment in the body of the
    code, because OCamlformat is annoying. *)
let construct_hand_string cards =
  (*==========================EXAMPLE===========================================
|Name Here        |Name Here       |Name Here       | Name Here      |Name Here       |
|--- Cost val --- |--- Cost val ---|--- Cost val ---|--- Cost val ---|--- Cost val ---|
|1 ) Attack val * |2 ) Debuff val  |3 ) Defend val  |4 ) Heal val    |5 ) Draw val    |
  ============================================================================
  asterisk is for multi effect cards
  *)
  let l_string l s =
    (* takes a string and increases or decreases its length to l by padding it
       with ' ' chars or taking a substring. *)
    let len = String.length s in
    if len > l then String.sub s 0 l
    else if len < l then
      let padding = String.make (l - len) ' ' in
      s ^ padding
    else s (* len = l *)
  in
  let three_digit_str i =
    (* creates a 3 character long string out of any int, with spaces padded in
       the back. caps at 999 or -99 *)
    if i > 0 then min i 999 |> string_of_int |> l_string 3
    else max i (-99) |> string_of_int |> l_string 3
  in
  let three_fdigit_str (f : float) =
    (* creates a 3 character long string out of any float, with spaces padded in
       the back. caps at 999 or -99 *)
    if f > 0. then min f 999. |> string_of_float |> l_string 3
    else max f (-99.) |> string_of_float |> l_string 3
  in
  let rec entry_range i1 i2 l =
    (* returns the entries from i1 to i2 from l. if i1 > List.length l, then it
       will return []. otherwise, it will [take] the things or something. fr. *)
    match l with
    | [] -> []
    | h :: t ->
        if i1 > 1 then entry_range (i1 - 1) (i2 - 1) t else List.take i2 l
  in
  let keyword_length_str k =
    let s = string_of_keyword k in
    let longest_keyword = String.length "Attack" in
    l_string longest_keyword s
  in
  (* variable that controls how many cards can be displayed in a row *)
  let cards_per_row = 7 in
  let rec construct_loop e_acc c_acc n_acc1 n_acc2 counter init_c lst =
    if counter - init_c >= cards_per_row then
      Printf.sprintf "%s\n%s\n%s\n%s" n_acc1 n_acc2 c_acc e_acc
    else
      match lst with
      | [] -> Printf.sprintf "%s\n%s\n%s\n%s" n_acc1 n_acc2 c_acc e_acc
      | card :: rest ->
          let effects = Cards.get_card_effect card in
          let e_acc' =
            e_acc
            ^
            match effects with
            | (eff, value) :: [] ->
                (* one effect *)
                l_string 2 (string_of_int counter)
                ^ ") " ^ keyword_length_str eff ^ " " ^ three_fdigit_str value
                ^ "  |"
            | (eff1, value1) :: rest ->
                (* multiple effects *)
                l_string 2 (string_of_int counter)
                ^ ") " ^ keyword_length_str eff1 ^ " " ^ three_fdigit_str value1
                ^ "* |"
            | [] -> failwith "Card has no effect"
          in
          let c_acc' =
            c_acc
            ^ Printf.sprintf "--- Cost %s ---|"
                (card |> Cards.get_card_energy |> three_digit_str)
          in
          let card_name_str = String.trim (Cards.get_card_name card) in
          let name_len = String.length card_name_str in
          if name_len > 16 then
            let name_line1 = String.sub card_name_str 0 16 in
            let name_line2 =
              String.sub card_name_str 16 (min (name_len - 16) 16)
              |> l_string 16
            in
            let n_acc1' = n_acc1 ^ name_line1 ^ "|" in
            let n_acc2' = n_acc2 ^ name_line2 ^ "|" in
            construct_loop e_acc' c_acc' n_acc1' n_acc2' (counter + 1) init_c
              rest
          else (* name can fit on the first line *)
            let name_line1 =
              String.sub card_name_str 0 name_len |> l_string 16
            in
            let n_acc1' = n_acc1 ^ name_line1 ^ "|" in
            let n_acc2' = n_acc2 ^ "                |" in
            construct_loop e_acc' c_acc' n_acc1' n_acc2' (counter + 1) init_c
              rest
  in
  let rec row_helper i counter acc =
    let input_cards = entry_range counter (counter + cards_per_row) cards in
    if i <= 1 then
      acc ^ "\n" ^ construct_loop "|" "|" "|" "|" counter counter input_cards
    else
      (* pull out the first [row] cards for processing i guess *)
      acc ^ "\n" ^ construct_loop "|" "|" "|" "|" counter counter input_cards
      |> row_helper (i - 1) (counter + cards_per_row)
  in
  let initial =
    let temp = List.length cards in
    if temp mod cards_per_row > 0 then (temp / cards_per_row) + 1
    else temp / cards_per_row
  in
  (* debugging prints lol *)
  (* initial |> string_of_int |> ( ^ ) "initial is: " |> print_endline; cards |>
     List.length |> string_of_int |> ( ^ ) "cards length is: " |>
     print_endline; *)
  row_helper initial 1 ""

(** [print_hand hand] displays the cards currently available to the player. *)
let print_hand hand =
  print_endline "\nYour current cards:";
  match hand with
  | [] -> print_endline "No cards in hand."
  | cards -> print_endline (construct_hand_string cards)

(** [print_card_details card] displays the name and numerical attributes of a
    selected card. *)
let print_card_details card =
  print_section "CARD INFO";
  Printf.printf "Name: %s\n" (Cards.get_card_name card);
  print_endline "Attributes:";
  List.iter
    (fun (keyword, amount) ->
      Printf.printf "- %s %f\n" (string_of_keyword keyword) amount)
    (Cards.get_card_effect card)

(** [print_shop player items] displays the available shop items, each as a
    block: its number and name, then for a good its score and any stat changes,
    then its buying and selling prices. The [|] on the score line lines up with
    the one on the price line. For example:
    {[
      6. Saffron
         Score: 24    | +2 ATK, +15 Max HP
         Buy: 40 gold | Sell: 24 gold
    ]} *)
let print_shop (player : Player.t) items =
  print_section "SHOP STATUS";
  print_endline "\nAvailable items:";
  match items with
  | [] -> print_endline "No items available."
  | items ->
      List.iteri
        (fun i (name, item_type, item_count, item_price, details) ->
          let number = Printf.sprintf "%d. " (i + 1) in
          let indent = String.make (String.length number) ' ' in
          let count = Printf.sprintf "Count: %d gold" item_count in
          let sell = Printf.sprintf "Price: %d gold" item_price in
          let width =
            match details with
            | Some (score, _ :: _) ->
                let energy_or_score =
                  if item_type = "Card" then
                    String.length (Printf.sprintf "Energy: %d" score)
                  else if item_type = "Good" then
                    String.length (Printf.sprintf "Score: %d" score)
                  else 0
                in
                max (String.length count) energy_or_score
            | _ -> String.length count
          in
          Printf.printf "\n%s%s\n" number name;
          (match details with
          | None -> ()
          | Some (energy_or_score_val, []) ->
              let var_text =
                if item_type = "Card" then "Energy: "
                else if item_type = "Good" then "Score: "
                else ""
              in
              Printf.printf "%s%s%d\n" indent var_text energy_or_score_val
          | Some (energy_or_score_val, effects) ->
              let var_text =
                if item_type = "Card" then "Energy: "
                else if item_type = "Good" then "Score: "
                else ""
              in
              Printf.printf "%s%-*s | %s\n" indent width
                (Printf.sprintf "%s%d" var_text energy_or_score_val)
                (String.concat ", " effects));
          Printf.printf "%s%-*s | %s\n" indent width count sell)
        items

(** [print_shop_inventory player] displays the player's current cards and goods
    inventory. *)
let print_shop_inventory player =
  print_section "YOUR INVENTORY";
  Printf.printf "Gold: %d\n" (Player.get_gold player);

  print_endline "\nCards:";
  let deck = Player.get_deck player in
  if Array.length deck = 0 then print_endline "No cards."
  else
    Array.iteri
      (fun i card ->
        Printf.printf "%d. %s (Cost: %d)\n" (i + 1) (Cards.get_card_name card)
          (Cards.get_card_energy card))
      deck;

  print_endline "\nGoods:";
  let goods = Player.get_goods player in
  if Array.length goods = 0 then print_endline "No goods."
  else
    Array.iteri
      (fun i (good, count) ->
        Printf.printf "%d. %s x%d (Value: %d each)\n" (i + 1) (Goods.name good)
          count (Goods.value good))
      goods

(** [print_shop_menu mode item_count] displays the current shop mode and
    available choices. *)
let print_shop_menu mode _item_count =
  print_endline ("\nCurrent mode: " ^ mode);
  print_endline "Choose a slot from 1-6.";
  Printf.printf "7. Switch to %s\n"
    (if mode = "Buying" then "Selling" else "Buying");
  if mode = "Selling" then (
    print_endline "8. Previous page";
    print_endline "9. Next page");
  print_endline "0. Leave shop";
  print_endline "\nEnter your choice:"

(** [print_buy_menu items] displays the available items and their prices. *)
let print_buy_menu items =
  print_section "BUY ITEMS";
  (match items with
  | [] -> print_endline "No items available."
  | items ->
      List.iteri
        (fun i (name, price) ->
          Printf.printf "%d. %s - %d gold\n" (i + 1) name price)
        items);
  print_endline "\n0. Back";
  print_endline "\nChoose an item to view its details:"

(** [print_sell_menu items current_page total_pages player] displays the goods
    available for selling, their selling prices, the player's current gold, and
    the current page number. *)
let print_sell_menu items current_page total_pages player =
  print_section "SELL GOODS";
  Printf.printf "Gold: %d\n" (Player.get_gold player);
  print_endline "";
  print_endline "Goods:";
  (match items with
  | [] -> print_endline "You have no goods on this page."
  | items ->
      List.iteri
        (fun i (name, price) ->
          Printf.printf "%d. %s - %d gold each\n" (i + 1) name price)
        items);
  print_endline "";
  Printf.printf "Page %d/%d\n\n" current_page total_pages;
  print_endline "Current mode: Selling";
  print_endline "Choose 1-6 to sell a good.";
  print_endline "7. Switch to Buying";
  print_endline "8. Next page";
  print_endline "9. Previous page";
  print_endline "0. Exit Shop/Sell";
  print_endline "\nEnter your choice:"

(** [print_card_purchase_options ()] displays the purchase and back options. *)
let print_card_purchase_options () =
  print_endline "\n1. Purchase";
  print_endline "0. Back";
  print_endline "\nEnter your choice:"

(** [print_shop_message message] displays a shop transaction message. *)
let print_shop_message message = Printf.printf "\n%s\n" message

(** [print_combat_status player enemies hand goods_value energy turn] displays
    the current combat information, remaining energy, and turn number. *)
let print_combat_status player enemies hand goods_value energy turn =
  print_section "COMBAT STATUS";
  print_player_stats player goods_value;
  List.iter print_enemy enemies;
  Printf.printf "\nEnergy remaining: %d" energy;
  Printf.printf "\nTurn: %d\n" turn;
  print_hand hand;
  print_endline ""

(** [print_reward amount] displays a gold reward. *)
let print_reward amount = Printf.printf "\nYou earned %d gold!\n" amount

(** [print_message message] displays a general message. *)
let print_message message = print_endline message

(** [print_selling_phase goods_value] displays the value of the goods held. *)
let print_selling_phase goods_value =
  print_section "FINAL SELLING PHASE";
  print_endline "";
  Printf.printf "Your goods are worth %d gold.\n" goods_value;
  print_endline "Goods have not been sold."

(** [print_final_report player score] displays the final report. *)
let print_final_report player score =
  print_section "FINAL REPORT";
  print_endline "";
  if Player.check_alive player then print_endline "The demo is complete!"
  else print_endline "You were defeated!";
  Printf.printf "\nFinal health: %d/%d\n" (Player.get_hp player)
    (Player.get_max_hp player);
  Printf.printf "Final damage: %d\n" (Player.get_atk player);
  Printf.printf "Final gold: %d\n" (Player.get_gold player);
  print_endline "\n================================";
  Printf.printf "FINAL SCORE: %d\n" score;
  print_endline "================================"

(** [print_goodbye ()] displays the closing message. *)
let print_goodbye () = print_endline "\nThanks for playing Sell the Spice!"
