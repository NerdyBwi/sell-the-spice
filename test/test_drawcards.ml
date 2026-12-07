open OUnit2
open SpiceLib

let make_rng () = Random.State.make [| 42 |]
let make_player () = Player.init_player "Test Player" 100 10 50 15 10
let make_enemy () = Enemies.make_enemy "el goblino" 30 5 10 6
let triad () = (make_rng (), make_player (), make_enemy ())
let make_card () = Cards.generate_card Common (make_rng ())

let get_enemy state =
  match Combat.get_enemies state with
  | [] -> assert_failure "No enemies"
  | h :: t -> h

(** Asserts that a result value is an [Ok], otherwise asserts a failure.*)
let assert_ok r =
  match r with
  | Ok _ -> ()
  | Error _ -> assert_failure "Expected Ok, got error!"

let make_combat rng amount =
  let player = make_player () in
  for i = 1 to amount do
    assert_ok (Player.add_card (Cards.generate_card Common rng) player)
  done;

  Combat.init_combat rng player [ make_enemy () ]

let test_init_combat _ =
  let rng = make_rng () in
  let combat = make_combat rng 3 in
  assert_equal "Test Player" (Player.get_name (Combat.get_player combat));
  assert_equal "el goblino" (Enemies.get_name (get_enemy combat));
  assert_bool "Combat should not initially be over"
    (not (Combat.is_over combat))

let test_draw_one _ =
  let rng = make_rng () in
  let combat = make_combat rng 10 in
  let initial_hand = Combat.get_hand combat in
  let draw_amount = 1 in
  let drawn_cards = Combat._draw_cards rng combat draw_amount in
  Combat._mutate_hand combat (initial_hand @ drawn_cards);
  let new_hand = Combat.get_hand combat in
  assert_bool "New hand and initial hand should not be the same."
    (not (initial_hand = new_hand));
  assert_equal
    ~printer:(fun _ ->
      Printf.sprintf "Expected new length of: %d, Received: %d"
        (List.length initial_hand + 1)
        (List.length new_hand))
    (List.length initial_hand + 1)
    (List.length new_hand)

let test_draw_many _ =
  let rng = make_rng () in
  let combat = make_combat rng 10 in
  let initial_hand = Combat.get_hand combat in
  let draw_amount = 4 in
  let drawn_cards = Combat._draw_cards rng combat draw_amount in
  Combat._mutate_hand combat (initial_hand @ drawn_cards);
  let new_hand = Combat.get_hand combat in
  assert_bool "New hand and initial hand should not be the same."
    (not (initial_hand = new_hand));
  assert_equal
    ~printer:(fun _ ->
      Printf.sprintf "Expected new length of: %d, Received: %d"
        (List.length initial_hand + draw_amount)
        (List.length new_hand))
    (List.length initial_hand + draw_amount)
    (List.length new_hand)

let test_card_with_draw _ =
  (* values to modify for this test *)
  let num_of_turns_played = 5 in
  let energy_cost = 0 in
  let num_cards_in_deck = 15 in
  (* actual testing part *)
  let rng, guy, antiguy = triad () in
  let pot_of_greed () =
    Cards._make_card "pot of greeeed" energy_cost [ (Draw, 2.) ]
  in
  for i = 1 to num_cards_in_deck do
    match Player.add_card (pot_of_greed ()) guy with
    | Error e -> assert_failure e
    | Ok _ -> ()
  done;
  let temp = Array.length (Player.get_deck guy) in
  assert_equal
    ~printer:(fun _ ->
      Printf.sprintf "Expected deck with number of cards: %d, Received: %d"
        num_cards_in_deck temp)
    num_cards_in_deck temp;
  let combat = Combat.init_combat rng guy [ antiguy ] in
  let play_a_card () =
    if Combat.get_energy combat > 0 then (
      let initial_len = List.length (Combat.get_hand combat) in
      (* play a pot of greed *)

      Combat.run_combat rng combat (Some 1);
      Combat.run_combat rng combat (Some 1);
      let after_len = List.length (Combat.get_hand combat) in
      (* should be initial hand - 1 + 2 = initial + 1 *)
      assert_equal
        ~printer:(fun _ ->
          Printf.sprintf "Expected hand with number of cards: %d, Received: %d"
            (initial_len + 1) after_len)
        (initial_len + 1) after_len)
    else
      Printf.fprintf stdout "Warning! No Energy left to play %s!"
        (Cards.get_card_name (pot_of_greed ()))
  in
  for i = 1 to num_of_turns_played do
    play_a_card ()
  done

let test_exhaustive_card_with_draw _ =
  (* values to modify for this test *)
  let num_of_turns_played = 5 in
  let energy_cost = 0 in
  (* leave energy as 0, if you would be so kind. *)
  let num_cards_in_deck = 5 in
  (* actual testing part *)
  let rng, guy, antiguy = triad () in
  let pot_of_greed () =
    Cards._make_card "pot of greeeed" energy_cost [ (Draw, 2.) ]
  in
  for i = 1 to num_cards_in_deck do
    match Player.add_card (pot_of_greed ()) guy with
    | Error e -> assert_failure e
    | Ok _ -> ()
  done;
  let temp = Array.length (Player.get_deck guy) in
  assert_equal
    ~printer:(fun _ ->
      Printf.sprintf "Expected deck with number of cards: %d, Received: %d"
        num_cards_in_deck temp)
    num_cards_in_deck temp;
  let combat = Combat.init_combat rng guy [ antiguy ] in
  let run_turn () =
    (* returns initial, then after*)
    let initial_len = List.length (Combat.get_hand combat) in
    (* play a pot of greed *)

    Combat.run_combat rng combat (Some 1);
    Combat.run_combat rng combat (Some 1);
    let after_len = List.length (Combat.get_hand combat) in
    (initial_len, after_len)
  in
  let play_a_card () =
    if Combat.get_energy combat <= 0 then
      Printf.fprintf stdout "Warning! No Energy left to play %s!"
        (Cards.get_card_name (pot_of_greed ()))
    else
      let initial_len, after_len = run_turn () in
      (* should be initial hand - 1 + 2, but actually + 0 because discard is
         empty, then + 1 because discard has one. we will run this for the
         second case, where one card has been discarded. *)
      assert_equal
        ~printer:(fun _ ->
          Printf.sprintf "Expected hand with number of cards: %d, Received: %d"
            initial_len after_len)
        initial_len after_len
  in
  (* testing the first case; initial - 1 + 0 *)
  let initial_len, after_len = run_turn () in
  assert_equal
    ~printer:(fun _ ->
      Printf.sprintf "Expected hand with number of cards: %d, Received: %d"
        (initial_len - 1) after_len)
    (initial_len - 1) after_len;

  for i = 1 to num_of_turns_played do
    play_a_card ()
  done

let deluxe_suite =
  "Drawing cards tests"
  >::: [
         "initialize combat" >:: test_init_combat;
         "drawing one card" >:: test_draw_one;
         "drawing multiple cards" >:: test_draw_many;
         "playing a card with effect draw" >:: test_card_with_draw;
         "playing a card with effect draw when there are not enough cards to \
          draw" >:: test_exhaustive_card_with_draw;
       ]

let () = run_test_tt_main deluxe_suite
