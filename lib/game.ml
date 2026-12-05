(* Game progression and coordination between modules. *)
type game_state = {
  stage : int;
  player : Player.t;
  rng : Random.State.t;
}

type encounter =
  | Fight
  | Shop

let max_stages = 2

(** number of cards the player starts with. must be >=1. *)
let initial_starting_cards_count = 3

(** [goods_value player] calculates the total value of the goods currently held
    by [player]. *)
let goods_value player = Goods.inventory_value (Player.get_goods player)

(** [display_stats player] displays the player's current statistics. *)
let display_stats player =
  Display.print_player_stats player (goods_value player)

(** [add_starting_cards player rng] adds eight starting cards to [player]'s
    deck. *)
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
    (Combat.get_energy combat);
  List.iter
    (fun enemy ->
      if not (Enemies.check_alive enemy) then Display.print_enemy_defeated enemy)
    enemies

(** [loop_shop rng title player] runs a shop encounter and returns the player
    after the player leaves the shop. *)
let loop_shop rng title player =
  Display.print_section title;
  let shop = Shop.init_shop rng player in

  let rec shop_loop state last_message =
    if Shop.check_shop_status state = Shop.Leaving then state.Shop.player
    else (
      (* Display feedback from the previous action. *)
      (match last_message with
      | Some message -> Display.print_shop_message message
      | None -> ());

      let items = Shop.get_all_data state.Shop.shop in
      let item_count = List.length items in
      let status = Shop.check_shop_status state in

      Display.print_shop state.Shop.player items;
      Display.print_shop_inventory state.Shop.player;

      let mode =
        match status with
        | Shop.Buying -> "Buying"
        | Shop.Selling -> "Selling"
        | Shop.Leaving -> "Leaving"
      in
      Display.print_shop_menu mode item_count;

      let choice = read_line () |> String.trim in
      let input =
        match int_of_string_opt choice with
        | Some number when number >= 1 && number <= item_count ->
            Some (number - 1)
        | Some number when number = item_count + 1 -> Some item_count
        | Some number when number = item_count + 2 -> Some (item_count + 1)
        | _ -> None
      in

      let updated_state, result = Shop.run_shop state input in
      let message =
        match result with
        | Shop.Complete -> "Action completed."
        | Shop.Empty_slot -> "That slot is empty."
        | Shop.Not_enough_gold -> "You don't have enough gold."
        | Shop.Not_enough_good -> "You don't have that good to sell."
        | Shop.Not_sellable -> "Cards cannot be sold."
        | Shop.Invalid_action -> "Invalid choice. Try again."
      in

      (* Carry the feedback into the next shop screen. *)
      shop_loop updated_state (Some message))
  in

  shop_loop shop None

(** [run_combat_encounter rng player] runs a combat encounter and returns the
    player after combat ends. *)
let run_combat_encounter rng player =
  Display.print_section "COMBAT";
  let enemies = Enemies.init_enemies rng 1 in
  let combat = Combat.init_combat rng player enemies in

  let rec combat_loop selected_index =
    if
      (not (Combat.is_over combat))
      && Player.check_alive (Combat.get_player combat)
    then (
      display_combat combat;

      let hand = Combat.get_hand combat in
      let hand_size = List.length hand in

      if hand_size = 0 then (
        (* No cards remain, so let Combat handle the end of the turn. *)
        Combat.run_combat rng combat None;
        combat_loop 0)
      else
        (* Keep the selected index within the current hand. *)
        let selected_index =
          if selected_index >= hand_size then 0 else max 0 selected_index
        in

        let selected_card = List.nth hand selected_index in

        Display.print_message
          ("Currently selected card: " ^ Cards.get_card_name selected_card);
        Display.print_message
          "Enter a card number to select it, or press Enter to keep the \
           current selection:";

        let selection = read_line () |> String.trim in

        let selected_index =
          match selection with
          | "" -> selected_index
          | _ -> (
              match int_of_string_opt selection with
              | Some number when number >= 1 && number <= hand_size ->
                  number - 1
              | _ ->
                  Display.print_message "Invalid card number.";
                  selected_index)
        in

        let selected_card = List.nth hand selected_index in

        Display.print_message
          ("Currently selected card: " ^ Cards.get_card_name selected_card);
        Display.print_message "Press 1 to play, 2 to cancel, or 3 to inspect:";

        let action = read_line () |> String.trim in

        match action with
        | "1" ->
            Combat.run_combat rng combat (Some (selected_index + 1));
            let new_hand_size = List.length (Combat.get_hand combat) in
            let next_index =
              if new_hand_size = 0 then 0
              else min selected_index (new_hand_size - 1)
            in
            combat_loop next_index
        | "2" -> combat_loop selected_index
        | "3" ->
            Display.print_card_details selected_card;
            Display.print_message "Press Enter to return to card selection.";
            ignore (read_line ());
            combat_loop selected_index
        | _ ->
            Display.print_message "Invalid action.";
            combat_loop selected_index)
  in

  combat_loop 0;
  let updated_player = Combat.get_player combat in

  if not (Player.check_alive updated_player) then (
    Display.print_message
      "You were defeated. Press Enter to display the final combat information.";
    ignore (read_line ());
    display_combat combat);

  Display.print_section "COMBAT OVER";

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

(** [choose_encounter rng] randomly selects a shop (30%) or fight (70%) using
    [rng]. *)
let choose_encounter rng = if Random.State.int rng 100 < 30 then Shop else Fight

(** [reward_player rng player] adds a random reward of 10-30 gold. *)
let reward_player rng player =
  let reward = 10 + Random.State.int rng 21 in
  Display.print_reward reward;
  match Player.add_gold reward player with
  | Ok () -> player
  | Error message ->
      Display.print_message ("Could not add reward: " ^ message);
      player

(** [first_fight state] executes the guaranteed first fight. *)
let first_fight state =
  Display.print_section "FIRST FIGHT";
  let updated_player = run_combat_encounter state.rng state.player in
  { state with player = updated_player }

(** [execute_stage state] executes the selected encounter. *)
let execute_stage state =
  Display.print_stage state.stage max_stages;
  match choose_encounter state.rng with
  | Fight ->
      let updated_player = run_combat_encounter state.rng state.player in
      { state with player = updated_player }
  | Shop ->
      let updated_player = loop_shop state.rng "SHOP" state.player in
      { state with player = updated_player }

(** [calculate_score player] calculates the final score. *)
let calculate_score player = Player.get_gold player + goods_value player

(** [sell_all_goods player] displays the final selling phase. Actual selling
    requires a player choice and a completed shop/selling interface; this
    function does not claim that goods have been sold. *)
let sell_all_goods player =
  Display.print_selling_phase (goods_value player);
  player

(** [finish_game player] displays the final report. *)
let finish_game player =
  let final_player = sell_all_goods player in
  let score = calculate_score final_player in
  Display.print_final_report final_player score;
  Display.print_goodbye ()

(** [game_loop state] continues through later stages until all stages are
    completed or the player is defeated. *)
let rec game_loop state =
  if state.stage > max_stages || not (Player.check_alive state.player) then
    finish_game state.player
  else
    let updated_state = execute_stage state in
    if Player.check_alive updated_state.player then
      game_loop { updated_state with stage = state.stage + 1 }
    else finish_game updated_state.player

(** [start_game seed name] initializes the player and runs the MS2 demo: the
    starting shop, the first battle, and the final report. *)
let start_game seed name =
  let rng = Random.State.make [| seed |] in
  Display.print_banner ();
  let player =
    Player.init_player name 100 5 100 (max 10 initial_starting_cards_count) 10
  in
  add_starting_cards player rng;
  display_stats player;
  let player_after_shop = loop_shop rng "STARTING SHOP" player in
  let state_after_shop = { stage = 1; player = player_after_shop; rng } in
  let state_after_fight = first_fight state_after_shop in
  finish_game state_after_fight.player
