open OUnit2
open SpiceLib

let make_rng () = Random.State.make [| 42 |]
let make_player () = Player.init_player "Test Player" 100 10 50 15 10
let make_enemy () = Enemies.make_enemy "el goblino" 30 5 10 6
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

let deluxe_suite =
  "Drawing cards tests"
  >::: [
         "initialize combat" >:: test_init_combat;
         "drawing one card" >:: test_draw_one;
         "drawing multiple cards" >:: test_draw_many;
       ]

let () = run_test_tt_main deluxe_suite
