open OUnit2
open SpiceLib.Cards

let test_card_getters _ =
  let card = _make_card "Test Attack" 2 [ (Attack, 5.0); (Defend, 3.0) ] in

  assert_equal "Test Attack" (get_card_name card);
  assert_equal 2 (get_card_energy card);
  assert_equal [ (Attack, 5.0); (Defend, 3.0) ] (get_card_effect card);
  assert_equal (-1337) (get_card_id card);
  let common1 = generate_from_id 1 in
  assert_equal "Attack" (get_card_name common1);
  assert_equal 1 (get_card_energy common1);
  assert_equal [ (Attack, 2.0) ] (get_card_effect common1);
  assert_equal 1 (get_card_id common1);

  let common7 = generate_from_id 7 in
  assert_equal "Poison Fumes" (get_card_name common7);
  assert_equal [ (Debuff Poison, 12.0) ] (get_card_effect common7);

  let rare3 = generate_from_id 16 in
  assert_equal "Blood Ritual" (get_card_name rare3);
  assert_equal 0 (get_card_energy rare3);
  assert_equal
    [ (Heal, -20.0); (Buff, 5.0); (Draw, 2.0) ]
    (get_card_effect rare3);

  let rare5 = generate_from_id 18 in
  assert_equal "Basilisk Poison" (get_card_name rare5);
  assert_equal 18 (get_card_id rare5)

let test_make_card _ =
  let card1 = _make_card "Heal" 0 [ (Heal, 10.0) ] in
  let card2 = _make_card "Poison" 1 [ (Debuff Poison, 5.0) ] in
  let card3 = _make_card "Weaken" 2 [ (Debuff Weaken, 3.0) ] in

  assert_equal "Heal" (get_card_name card1);
  assert_equal 0 (get_card_energy card1);
  assert_equal [ (Heal, 10.0) ] (get_card_effect card1);

  assert_equal "Poison" (get_card_name card2);
  assert_equal [ (Debuff Poison, 5.0) ] (get_card_effect card2);

  assert_equal "Weaken" (get_card_name card3);
  assert_equal [ (Debuff Weaken, 3.0) ] (get_card_effect card3)

let test_generate_from_id _ =
  let expected_names =
    [|
      "Attack";
      "Defend";
      "Take a Breath";
      "Drawn Blade";
      "Nick";
      "Shield Bash";
      "Poison Fumes";
      "Riposte";
      "Heavy Strike";
      "Pot of Greed";
      "Adrenaline";
      "Second Wind";
      "Paralytic Dart";
      "Falling Star";
      "Camel Blessing";
      "Blood Ritual";
      "Bulwark";
      "Basilisk Poison";
    |]
  in

  for id = 1 to 18 do
    let card = generate_from_id id in
    assert_equal id (get_card_id card);
    assert_equal expected_names.(id - 1) (get_card_name card)
  done

let test_invalid_card_ids _ =
  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id 0);

  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id (-1));

  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id 19);

  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id 100)

let test_generate_card _ =
  let seeds = [| 0; 1; 17; 42; 100 |] in

  for i = 0 to Array.length seeds - 1 do
    let seed = seeds.(i) in
    let generate () = randomize_rarity (Random.State.make [| seed |]) in

    let rarity = generate () in
    let same_rarity = generate () in

    assert_equal rarity same_rarity;

    assert_bool "Generated rarity should be valid"
      (rarity = Common || rarity = Uncommon || rarity = Rare)
  done

let test_randomize_rarity _ =
  let seeds = [| 0; 1; 17; 42; 100; 123; 456; 789 |] in

  for i = 0 to Array.length seeds - 1 do
    let seed = seeds.(i) in

    let generate () = randomize_rarity (Random.State.make [| seed |]) in

    let rarity = generate () in
    let same_rarity = generate () in

    assert_equal rarity same_rarity;

    assert_bool "Generated rarity should be either common, uncommon, or rare"
      (rarity = Common || rarity = Uncommon || rarity = Rare)
  done

let tests =
  "test suite"
  >::: [
         "card getters" >:: test_card_getters;
         "make cards" >:: test_make_card;
         "generate from id" >:: test_generate_from_id;
         "invalid card ids" >:: test_invalid_card_ids;
         "generate card" >:: test_generate_card;
         "randomize rarity" >:: test_randomize_rarity;
       ]

let _ = run_test_tt_main tests
