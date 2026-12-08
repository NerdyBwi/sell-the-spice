open OUnit2
open SpiceLib
open Cards

let test_card_getters _ =
  assert_equal "Attack" (get_card_name common1);
  assert_equal 1 (get_card_energy common1);
  assert_equal [ (Attack, 2.0) ] (get_card_effect common1);
  assert_equal 1 (get_card_id common1);

  assert_equal "Poison Fumes" (get_card_name common7);
  assert_equal [ (Debuff Poison, 12.0) ] (get_card_effect common7);

  assert_equal "Blood Ritual" (get_card_name rare3);
  assert_equal 0 (get_card_energy rare3);
  assert_equal
    [ (Heal, -20.0); (Buff, 5.0); (Draw, 2.0) ]
    (get_card_effect rare3);

  assert_equal "Basilisk Poison" (get_card_name rare5);
  assert_equal 18 (get_card_id rare5)

let test_generate_from_id _ =
  assert_equal common1 (generate_from_id 1);
  assert_equal common7 (generate_from_id 7);
  assert_equal uncommon1 (generate_from_id 8);
  assert_equal uncommon6 (generate_from_id 13);
  assert_equal rare1 (generate_from_id 14);
  assert_equal rare5 (generate_from_id 18);

  for id = 1 to 18 do
    let card = generate_from_id id in
    assert_equal id (get_card_id card)
  done

let test_invalid_card_ids _ =
  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id 0);

  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id (-1));

  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id 19);

  assert_raises (Failure "Invalid card ID") (fun () -> generate_from_id 100)

let test_card_pools _ =
  assert_equal 7 (Array.length common_pool);
  assert_equal 6 (Array.length uncommon_pool);
  assert_equal 5 (Array.length rare_pool);
  assert_equal 18 (Array.length ordered_cards);

  for i = 0 to Array.length common_pool - 1 do
    let card = common_pool.(i) in
    assert_bool "Common card should have an ID from 1 to 7"
      (get_card_id card >= 1 && get_card_id card <= 7)
  done;

  for i = 0 to Array.length uncommon_pool - 1 do
    let card = uncommon_pool.(i) in
    assert_bool "Uncommon card should have an ID from 8 to 13"
      (get_card_id card >= 8 && get_card_id card <= 13)
  done;

  for i = 0 to Array.length rare_pool - 1 do
    let card = rare_pool.(i) in
    assert_bool "Rare card should have an ID from 14 to 18"
      (get_card_id card >= 14 && get_card_id card <= 18)
  done

let test_generate_from_pool _ =
  let seeds = [| 0; 1; 17; 42; 100 |] in

  for i = 0 to Array.length seeds - 1 do
    let seed = seeds.(i) in

    let generate pool =
      generate_from_pool (Random.State.make [| seed |]) pool
    in

    let common = generate common_pool in
    let same_common = generate common_pool in

    let uncommon = generate uncommon_pool in
    let same_uncommon = generate uncommon_pool in

    let rare = generate rare_pool in
    let same_rare = generate rare_pool in

    assert_equal common same_common;
    assert_equal uncommon same_uncommon;
    assert_equal rare same_rare;

    assert_bool "Generated card should belong to common pool"
      (Array.exists (fun card -> card = common) common_pool);

    assert_bool "Generated card should belong to uncommon pool"
      (Array.exists (fun card -> card = uncommon) uncommon_pool);

    assert_bool "Generated card should belong to rare pool"
      (Array.exists (fun card -> card = rare) rare_pool)
  done

let test_generate_card _ =
  let seeds = [| 0; 1; 17; 42; 100 |] in

  for i = 0 to Array.length seeds - 1 do
    let seed = seeds.(i) in

    let generate rarity = generate_card rarity (Random.State.make [| seed |]) in

    let common = generate Common in
    let uncommon = generate Uncommon in
    let rare = generate Rare in

    assert_bool "Generated common card should belong to common pool"
      (Array.exists (fun card -> card = common) common_pool);

    assert_bool "Generated uncommon card should belong to uncommon pool"
      (Array.exists (fun card -> card = uncommon) uncommon_pool);

    assert_bool "Generated rare card should belong to rare pool"
      (Array.exists (fun card -> card = rare) rare_pool);

    assert_equal common (generate Common);
    assert_equal uncommon (generate Uncommon);
    assert_equal rare (generate Rare)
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

let test_empty_card_pool _ =
  let seed = Random.State.make [| 42 |] in

  assert_raises (Invalid_argument "Random.int") (fun () ->
      generate_from_pool seed [||])

let tests =
  "test suite"
  >::: [
         "card getters" >:: test_card_getters;
         "generate from id" >:: test_generate_from_id;
         "invalid card ids" >:: test_invalid_card_ids;
         "card pools" >:: test_card_pools;
         "generate from pool" >:: test_generate_from_pool;
         "generate card" >:: test_generate_card;
         "randomize rarity" >:: test_randomize_rarity;
         "empty card pool" >:: test_empty_card_pool;
       ]

let _ = run_test_tt_main tests
