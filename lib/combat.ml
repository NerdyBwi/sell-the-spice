(** Handles turn-based interactions between the player, enemies, and cards *)

type status =
  | Ongoing
  | Finished

type t = {
  player : Player.t;
  mutable block : int;
  mutable enemies : Enemies.t list;
  mutable status : status;
  mutable turn : int;
  mutable energy : int;
  (* i've never played slay the spire btw *)
  mutable draw_pile : Cards.t list;
  mutable discard_pile : Cards.t list;
  mutable hand : Cards.t list;
  mutable selected : Cards.t option * Cards.t list;
      (* contains the card currently selected and the hand to replace the
         current hand if the card is used. *)
}

(**Variable that can be changed internally to change the number of energy points
   the player receives per turn. *)
let default_energy_per_turn = 3

(**Variable that can be changed internally to change the number of cards drawn
   per turn. *)
let default_cards_drawn_per_turn = 5

(** float * int operator *)
let ( *.* ) f i = f *. float_of_int i

(** int * float operator *)
let ( **. ) i f = float_of_int i *. f

(* ============================================================================
   State functions
   ============================================================================ *)

(** Retrieves the player in the combat encounter. *)
let get_player s = s.player

(** Retrieves the enemies in the combat encounter. *)
let get_enemies s = s.enemies

(** [get_block state] retrieves the player's current temporary block. *)
let get_block s = s.block

(** [get_turn state] retrieves the current turn number. *)
let get_turn s = s.turn

(** Retrieves the cards currently in the player's hand. *)
let get_hand s = s.hand

(** [get_energy state] retrieves how many cards have been played on the current
    turn. *)
let get_energy s = s.energy

(**[get_draw_pile state] retrieves the draw pile *)
let get_draw_pile s = s.draw_pile

(**[get_discard_pile state] retrieves the draw pile *)
let get_discard_pile s = s.discard_pile

(**[get_selected_card_opt state] retrieves the selected card as an option.*)
let get_selected_card_opt s = fst s.selected

(**[get_selected_new_hand state] retrieves the new hand if the selected card
   were to be played and removed. *)
let get_selected_new_hand s = snd s.selected

(**[mutate_draw_pile state new_draw_pile] mutates the draw pile to be
   [new_draw_pile]*)
let mutate_draw_pile s d = s.draw_pile <- d

(**[mutate_discard_pile state new_discard_pile] mutates the draw pile to be
   [new_discard_pile]*)
let mutate_discard_pile s d = s.discard_pile <- d

(**[mutate_hand state new_hand] mutates the current combat state's hand to be
   [new_hand]*)
let mutate_hand s d = s.hand <- d

(**[mutate_selected state card_opt new_hand] mutates the current combat state's
   selected field to be [card_opt, new_hand]*)
let mutate_selected s c_opt nh = s.selected <- (c_opt, nh)

(**[mutate_energy state value] mutates the current combat state's energy to be
   [value]*)
let mutate_energy s v = s.energy <- v

(** [is_over state] checks if the combat encounter has ended. *)
let is_over s =
  match s.status with
  | Ongoing -> false
  | Finished -> true

(* ============================================================================
   Turn functions
   ============================================================================ *)

(** error string for if shuffling somehow fails, (which it should never do, of
    course). *)
let shuffle_error e =
  Printf.sprintf
    "Unexpected error: [%s] from attempting to shuffle the deck of cards while \
     in combat!"
    e

(** match case that raises an exception if a shuffle failed. *)
let shuffle_is_ok r =
  match r with
  | Ok _ -> ()
  | Error e -> failwith (shuffle_error e)

(**[draw_card state] draws a card from the draw pile field. The drawn card is
   removed from the draw pile and returned as a result. Returns an [Error] if no
   more cards can be drawn.

   This function only ever draws from the draw pile. *)
let draw_card state =
  let draw_pile = get_draw_pile state in
  match draw_pile with
  | card :: rest ->
      mutate_draw_pile state rest;
      Ok card
  | [] -> Error ()

(**[revive_draw_pile state] moves the cards from the discard pile into the draw
   pile, shuffles the draw pile, and then empties the discard pile. *)
let revive_draw_pile rng state =
  let frankenstein =
    get_draw_pile state @ get_discard_pile state |> Array.of_list
  in
  shuffle_is_ok (Player.shuffle_deck rng frankenstein);
  mutate_draw_pile state (Array.to_list frankenstein);
  mutate_discard_pile state []

(**[draw_cards rng state amount] takes a combat state and draws [amount] cards
   from the [draw_pile].

   If all cards from the [draw_pile] have been drawn, it will move the
   [discard_pile] into the [draw_pile] and attempt to draw the remaining cards.
   If this redraw fails, then the new hand drawn will be left at the
   less-than-maximum hand size.*)
let draw_cards rng state amount =
  let rec draw_loop acc state counter =
    (* draws cards from the draw pile until the draw pile is empty or the max
       cards per turn has been hit. *)
    if counter < amount then
      match draw_card state with
      | Ok card -> draw_loop (card :: acc) state (counter + 1)
      | Error _ -> (* no more cards in draw pile *) Error acc
    else (* max cards have been drawn *)
      Ok acc
  in
  let draw_pile_hand = draw_loop [] state 0 in
  let redrawn_hand =
    match draw_pile_hand with
    | Ok lst -> (* no problems in the draw process, we can use this *) lst
    | Error lst -> (
        (* we need to check the discard pile for more cards *)
        revive_draw_pile rng state;
        match draw_loop lst state (List.length lst) with
        | Ok thing -> (* now we have a good hand *) thing
        | Error thing ->
            (* this hand is short of cards, but that's the player's fault, not
               ours. *)
            thing)
  in
  redrawn_hand

(**[draw_hand rng state amount] is a wrapper function that mutates the hand
   after drawing cards. *)
let draw_hand rng state amount =
  let redrawn_hand = draw_cards rng state amount in
  mutate_hand state redrawn_hand

(** [init_combat rng player enemies] initializes a combat encounter (state)
    between [player] and [enemies]. *)
let init_combat rng (player : Player.t) (enemies : Enemies.t list) =
  let draw_pile = Player.get_deck player in
  shuffle_is_ok (Player.shuffle_deck rng draw_pile)
  (* we always expect this to be ok*);
  let state =
    {
      player;
      block = 0;
      enemies;
      status = Ongoing;
      turn = 1;
      energy = default_energy_per_turn;
      draw_pile = Array.to_list draw_pile;
      discard_pile = [];
      hand = [];
      selected = (None, []);
    }
  in
  draw_hand rng state default_cards_drawn_per_turn;
  state

(** Helper function [find_enemy enemies] finds the first enemy in a list of
    enemies that is not dead and returns it as an option.*)
let find_enemy lst =
  List.fold_left
    (fun acc e -> if Enemies.check_alive e then Some e else acc)
    None lst

(** [deal_damage_to_enemy damage target] applies [damage] to [target], absorbing
    damage with [target]'s block before reducing HP. *)
let deal_damage_to_enemy damage target =
  let damage = max 0 damage in
  let block = Enemies.get_block target in
  let absorbed = min block damage in
  Enemies.set_block (block - absorbed) target;
  let remaining = damage - absorbed in
  if remaining > 0 then Enemies.add_hp (-remaining) target else Ok ()

(** [deal_damage_to_player damage state] applies [damage] to the player in
    [state], absorbing damage with [state.block] before reducing HP. *)
let deal_damage_to_player damage state =
  let damage = max 0 damage in
  let absorbed = min state.block damage in
  state.block <- state.block - absorbed;
  let remaining = damage - absorbed in
  if remaining > 0 && Player.check_alive state.player then
    ignore (Player.add_hp (-remaining) state.player)

(** [execute_enemy_turn enemy state] resolves [enemy]'s planned action. *)
let execute_enemy_turn enemy state =
  if Enemies.check_alive enemy then begin
    Enemies.set_block 0 enemy;
    match Enemies.get_intent enemy with
    | Enemies.Attack damage -> deal_damage_to_player damage state
    | Enemies.Defend amount -> Enemies.set_block amount enemy
    | Enemies.Pass -> ()
  end

(** [use_card card state] performs the effect of the [card] during the player's
    turn. Returns the newly drawn cards if the [card] played was of type [Draw].
    Returns an Error if the card cannot be played. *)
let use_card rng (c : Cards.t) (s : t) =
  let open Cards in
  let effects = get_card_effect c in
  (* temporary implementation will only trigger the first effect listed: *)
  let keyword, value =
    match effects with
    | [] -> failwith "Unimplemented exception: no effects"
    | h :: t -> h
  in
  let cost = get_card_energy c in
  if cost > get_energy s then Error "Not enough energy to play card"
  else
    let outcome =
      match keyword with
      | Attack -> (
          match find_enemy s.enemies with
          | None -> Error "No enemies available that can be targetted!"
          | Some target -> (
              let damage = Player.get_atk (get_player s) * value in
              match Enemies.add_hp (-1 * damage) target with
              | Ok () -> Ok None
              | Error e -> Error e))
      | Defend ->
          s.block <- s.block + value;
          Ok None
      | Heal -> (
          match Player.add_hp value (get_player s) with
          | Ok () -> Ok None
          | Error e -> Error e)
      | Draw ->
          let new_cards = draw_cards rng s value in
          Ok (Some new_cards)
      | Buff -> Error "Unimplmented card type: Buff"
    in
    match outcome with
    | Ok thing ->
        (* card was used successfully *)
        mutate_energy s (get_energy s - cost);
        Ok thing
    | Error e -> Error e

(** [select_card input state] finds the card associated with [input] from the
    player's hand, returning the card and the hand with the card removed.

    Returns an Error if the card cannot be selected / the input is invalid. *)
let select_card (i : int) (s : t) =
  if i < 0 then Error "Invalid input, cannot select a negative hand index."
  else
    let hand = get_hand s in
    let size = List.length hand in
    if i >= size then Error "Invalid input"
    else
      let helper_choose_card acc card =
        (* takes a card, checks if the input matches the current index, then
           choose to keep the new card or to add it to the new hand and
           increments the index. *)
        let held, temp_hand, loc = acc in
        if i = loc then (* is the target card *)
          (Some card, temp_hand, loc + 1)
        else (* not the target card *)
          (held, card :: temp_hand, loc + 1)
      in

      let selected_card_opt, new_hand, _ =
        List.fold_left helper_choose_card (None, [], 0) hand
      in
      match selected_card_opt with
      | None ->
          (* this branch should never occur in theory *)
          Error "Could not find card in hand"
      | Some selected_card -> Ok (selected_card, List.rev new_hand)

(** [play_card card new_hand state] plays the card associated with [input] from
    the player's hand. Returns an Error if the card cannot be played / the input
    is invalid. *)
let play_card rng (card : Cards.t) (new_hand : Cards.t list) (s : t) =
  match use_card rng card s with
  | Error e -> (* card was not consumed, so we don't remove it *) Error e
  | Ok new_cards_opt -> (
      (* card was consumed, so we discard it and remove it from hand.*)
      mutate_selected s None [];
      let current_discard = get_discard_pile s in
      let new_discard = card :: current_discard in
      mutate_discard_pile s new_discard;
      match new_cards_opt with
      | None ->
          (* the condition of the deck wasn't changed, so we can change it
             here: *)
          Ok (mutate_hand s new_hand)
      | Some new_cards ->
          (* we have new cards to add to our hand: *)
          let new_hand' = new_cards @ new_hand in
          Ok (mutate_hand s new_hand'))

(** obsolete function for previous implementation of play_card, which selected
    and played the card in the same process.*)
let select_and_play_card rng (input : int) (state : t) : (unit, string) result =
  match select_card input state with
  | Error e -> Error e
  | Ok (selected_card, new_hand) -> play_card rng selected_card new_hand state

(** Helper function that checks if a combat ending condition has been met. *)
let check_finish state =
  (not (Player.check_alive (get_player state)))
  || find_enemy (get_enemies state) = None

(** [end_turn rng state] ends the player's turn and executes the enemies' turn.
*)
let end_turn (rng : Random.State.t) (state : t) =
  if check_finish state then state.status <- Finished
  else begin
    (* put the remaining hand into the discard pile *)
    get_hand state @ get_discard_pile state |> mutate_discard_pile state;
    (* draws a new hand at the end of the player's turn *)
    draw_hand rng state default_cards_drawn_per_turn;
    List.iter (fun enemy -> execute_enemy_turn enemy state) state.enemies;
    state.block <- 0;
    state.energy <- default_energy_per_turn;
    state.turn <- state.turn + 1;
    List.iter
      (fun enemy ->
        if Enemies.check_alive enemy then begin
          Enemies.scale_turn state.turn enemy;
          ignore (Enemies.choose_next_intent rng enemy)
        end)
      state.enemies;
    (* rechecks if the player has been killed *)
    if check_finish state then state.status <- Finished
  end

(**Helper function that checks if any end turn conditions have been met.
   Specifically checks if there any valid enemies remaining, if the player is
   dead, or if the game is over.

   Does not check if the number of cards played has reached the maximum. *)
let end_turn_condition state =
  (* ending turn automatically upon hand being empty is no longer supported *)
  find_enemy (get_enemies state) = None
  || (not (Player.check_alive (get_player state)))
  || is_over state (* this condition is probably never met... *)

(** [run_combat rng state input] advances the combat phase by modifying [state]
    when given an [input] action. [None] inputs are needed to initiate enemy
    turns or something. *)
let run_combat (rng : Random.State.t) (state : t) (input_opt : int option) =
  if end_turn_condition state then
    (* an automatic end turn condition has been met *)
    end_turn rng state
  else (* it is the player's turn. *)
    match input_opt with
    | None ->
        (*probably an invalid input, we'll just ignore it and do nothing*)
        ()
    | Some input ->
        (if input = 0 then (* input 0 is our end turn button / action *)
           end_turn rng state
         else
           match get_selected_card_opt state with
           | Some card ->
               if
                 (* 1 is yes, 2 is no*)
                 input = 1
               then
                 if state.energy <= 0 then (* do nothing *) ()
                 else (* play the card *)
                   match
                     play_card rng card (get_selected_new_hand state) state
                   with
                   | Ok _ -> ()
                   | Error e -> ()
               else if input = 2 then (* deselect the current card *)
                 mutate_selected state None []
               else (* ignore invalid inputs *) ()
           | None -> (
               (* we need to select a card now *)
               match select_card (input - 1) state with
               | Error e -> (* probably invalid input *) ()
               | Ok (chosen_card, new_hand) ->
                   mutate_selected state (Some chosen_card) new_hand));
        (* recheck end turn conditions *)
        if end_turn_condition state then end_turn rng state

(* ============================================================================
   Testing Shell functions
   ============================================================================ *)
let _mutate_hand = mutate_hand
let _draw_card = draw_card
let _draw_cards = draw_cards
let _draw_hand = draw_hand
let _end_turn = end_turn
let _play_card = play_card
let _select_card = select_card
let _select_and_play_card = select_and_play_card
