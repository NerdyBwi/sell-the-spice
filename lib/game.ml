(* Game progression and coordination between modules. *)
type game_state = {
  stage : int;
  player : Player.t;
  rng : Random.State.t;
  combats_in_row : int;
  previous_was_shop : bool;
}

type encounter =
  | Fight
  | Shop

let max_stages = 10

(** number of cards the player starts with. must be >=1. *)
let initial_starting_cards_count = 3

(** [goods_value player] calculates the total value of the goods currently held
    by [player]. *)
let goods_value player = Goods.inventory_value (Player.get_goods player)

(** [display_stats player] displays the player's current statistics. *)
let display_stats player =
  Display.print_player_stats player (goods_value player)

(** [add_starting_cards player rng] adds the starting cards to [player]'s deck.
*)
let add_starting_cards player rng =
  let make_card () = Cards.(generate_card Common rng) in
  for _ = 1 to initial_starting_cards_count do
    match Player.add_card (make_card ()) player with
    | Ok () -> ()
    | Error message -> failwith message
  done

(** [display_combat combat] displays the current combat status and any defeated
    enemies. *)
let display_combat combat =
  let player = Combat.get_player combat in
  let enemies = Combat.get_enemies combat in
  let hand = Combat.get_hand combat in
  Display.print_combat_status player enemies hand (goods_value player)
    (Combat.get_energy combat) (Combat.get_turn combat);
  List.iter
    (fun enemy ->
      if not (Enemies.check_alive enemy) then Display.print_enemy_defeated enemy)
    enemies

(** [shop_result_message result] displays feedback for a shop action. *)
let shop_result_message = function
  | Shop.Complete -> Display.print_shop_message "Action completed."
  | Shop.Empty_slot -> Display.print_shop_message "That slot is empty."
  | Shop.Not_enough_gold ->
      Display.print_shop_message "You don't have enough gold."
  | Shop.Not_enough_good ->
      Display.print_shop_message "You don't have enough of that good."
  | Shop.Not_sellable -> Display.print_shop_message "Cards cannot be sold."
  | Shop.Invalid_action ->
      Display.print_shop_message "Invalid choice. Try again."
  | Shop.No_previous_page ->
      Display.print_shop_message "You are already on the first page."
  | Shop.No_next_page -> Display.print_shop_message "There are no more pages."

(** [loop_shop rng title player] runs a shop encounter and returns the player
    after the player leaves the shop. *)
let loop_shop rng title player =
  Display.print_section title;
  let shop = Shop.init_shop rng player in
  let rec shop_loop state =
    if Shop.get_status state = Shop.Leaving then player
    else
      let status = Shop.get_status state in
      let mode =
        match status with
        | Shop.Buying -> "Buying"
        | Shop.Selling -> "Selling"
        | Shop.Leaving -> "Leaving"
      in

      (match Shop.get_selected state with
      | None ->
          let items = Shop.get_menu_data state in
          Display.print_shop player items;
          Display.print_shop_inventory player;
          Display.print_shop_menu mode (List.length items)
      | Some selected ->
          let name = Shop.get_item_name state (selected - 1) in
          let price =
            match Shop.get_price state (selected - 1) with
            | Some value -> value
            | None -> 0
          in
          Display.print_section "SELECTED ITEM";
          Printf.printf "%s | Unit price: %d gold\n" name price;
          Display.print_message
            "Choose 1 for 1x, 2 for 5x, 3 for 10x, 4 for 25x, 5 for 50x, or 6 \
             for 100x. Enter 0 to go back.");

      let input = read_line () |> String.trim in
      let choice = int_of_string_opt input in
      let updated_state, result = Shop.run_shop state choice in

      (match result with
      | Shop.Complete -> Display.print_shop_message "Action completed."
      | Shop.Empty_slot -> Display.print_shop_message "That slot is empty."
      | Shop.Not_enough_gold ->
          Display.print_shop_message "You don't have enough gold."
      | Shop.Not_enough_good ->
          Display.print_shop_message "You don't have enough of that good."
      | Shop.Not_sellable -> Display.print_shop_message "Cards cannot be sold."
      | Shop.Invalid_action ->
          Display.print_shop_message "Invalid choice. Try again."
      | Shop.No_previous_page ->
          Display.print_shop_message "You are already on the first page."
      | Shop.No_next_page ->
          Display.print_shop_message "There are no more pages.");

      shop_loop updated_state
  in
  shop_loop initial_shop None 0

(** [run_combat_encounter_with_enemies rng player enemies] runs a combat
    encounter against [enemies] and returns the updated player. *)
let run_combat_encounter_with_enemies rng player enemies title =
  Display.print_section title;
  let combat = Combat.init_combat rng player enemies in
  let rec combat_loop () =
    if
      (not (Combat.is_over combat))
      && Player.check_alive (Combat.get_player combat)
    then (
      display_combat combat;
      let selected_card = Combat.get_selected_card_opt combat in
      (match selected_card with
      | None ->
          Display.print_message "Currently selected card: None";
          Display.print_message
            "Enter a card number to select it, or press 0 to end your turn:";
          let action = read_line () |> String.trim in
          Combat.run_combat rng combat (int_of_string_opt action)
      | Some card -> (
          Display.print_message
            ("Currently selected card: " ^ Cards.get_card_name card);
          Display.print_message "Press 1 to play, 2 to cancel, or 3 to inspect:";
          let action = read_line () |> String.trim in
          match action with
          | "3" ->
              Display.print_card_details card;
              Display.print_message "Press Enter to return to card selection.";
              ignore (read_line ())
          | _ -> Combat.run_combat rng combat (int_of_string_opt action)));
      combat_loop ())
  in
  combat_loop ();
  let updated_player = Combat.get_player combat in
  if not (Player.check_alive updated_player) then (
    Display.print_message
      "You were defeated. Press Enter to display the final combat information.";
    ignore (read_line ());
    display_combat combat);
  Display.print_section "COMBAT OVER";
  print_endline "";
  if Player.check_alive updated_player then
    List.iter
      (fun enemy ->
        if not (Enemies.check_alive enemy) then
          let reward = Enemies.get_gold_drop rng enemy in
          match Player.add_gold reward updated_player with
          | Ok () -> Display.print_reward reward
          | Error message -> Display.print_message message)
      enemies
  else Display.print_message "You were defeated.";
  updated_player

(** [run_combat_encounter rng player] runs a normal combat encounter. *)
let run_combat_encounter rng player =
  run_combat_encounter_with_enemies rng player
    (Enemies.init_enemies rng 1)
    "COMBAT"

(** [run_boss_encounter rng player] runs the final boss encounter. *)
let run_boss_encounter rng player =
  let boss = Enemies._pull_enemy 2 0 in
  run_combat_encounter_with_enemies rng player [ boss ] "BOSS FIGHT"

(** [choose_encounter rng] randomly selects a shop (30%) or fight (70%) using
    [rng]. *)
let choose_encounter rng = if Random.State.int rng 100 < 30 then Shop else Fight

(** [next_encounter state] applies the encounter guarantees and then uses the
    30/70 roll for stages that are not forced. *)
let next_encounter state =
  if state.stage = 1 || state.stage = 8 || state.stage = 10 then Fight
  else if state.stage = 9 then Shop
  else if state.previous_was_shop || state.combats_in_row >= 3 then
    if state.previous_was_shop then Fight else Shop
  else if state.stage = 7 && state.combats_in_row >= 2 then Shop
  else choose_encounter state.rng

(** [update_progress state encounter updated_player] updates the stage and
    encounter streak after an encounter. *)
let update_progress state encounter updated_player =
  {
    state with
    stage = state.stage + 1;
    player = updated_player;
    combats_in_row = (if encounter = Fight then state.combats_in_row + 1 else 0);
    previous_was_shop = encounter = Shop;
  }

(** [execute_stage state] executes the selected encounter. *)
let execute_stage state =
  Display.print_stage state.stage max_stages;
  let encounter = next_encounter state in
  match encounter with
  | Fight ->
      let updated_player =
        if state.stage = 10 then run_boss_encounter state.rng state.player
        else run_combat_encounter state.rng state.player
      in
      update_progress state Fight updated_player
  | Shop ->
      let updated_player = loop_shop state.rng "SHOP" state.player in
      update_progress state Shop updated_player

(** [calculate_score player] calculates the final score. *)
let calculate_score player = Player.get_gold player + goods_value player

(** [sell_all_goods player] displays the final selling phase. *)
let sell_all_goods player =
  Display.print_selling_phase (goods_value player);
  player

(** [finish_game player] displays the final report. *)
let finish_game player =
  let final_player = sell_all_goods player in
  let score = calculate_score final_player in
  Display.print_final_report final_player score;
  Display.print_goodbye ()

(** [game_loop state] continues through all stages until they are completed or
    the player is defeated. *)
let rec game_loop state =
  if state.stage > max_stages || not (Player.check_alive state.player) then
    finish_game state.player
  else
    let updated_state = execute_stage state in
    if Player.check_alive updated_state.player then game_loop updated_state
    else finish_game updated_state.player

(** [start_game seed name] runs the guaranteed starting shop and first combat,
    followed by ten additional stages. *)
let start_game seed name =
  let rng = Random.State.make [| seed |] in
  Display.print_banner ();
  let player =
    Player.init_player name 100 5 100 (max 10 initial_starting_cards_count) 10
  in
  add_starting_cards player rng;
  display_stats player;
  let player_after_shop = loop_shop rng "STARTING SHOP" player in
  Display.print_stage 1 max_stages;
  let first_fight_player = run_combat_encounter rng player_after_shop in
  let state =
    {
      stage = 2;
      player = first_fight_player;
      rng;
      combats_in_row = 1;
      previous_was_shop = false;
    }
  in
  if Player.check_alive first_fight_player then game_loop state
  else finish_game first_fight_player
